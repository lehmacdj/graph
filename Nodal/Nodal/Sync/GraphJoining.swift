//
//  GraphJoining.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import Foundation
import GraphStore
import GraphSync
import SyncService

/// Joining a synced graph, from its storage to the new graph on this device
/// (docs/storage-sync/commands-and-configuration.md, Settings in the app). Nothing is created
/// before the last step. After it, whatever engine syncs the graph reads the history, also if the app was
/// closed meanwhile.
@MainActor
@Observable
final class GraphJoining {
    enum Step: Hashable {
        /// Which storage, if it isn't one of the known buckets.
        case storage
        /// Which of those in the storage.
        case graphs
        /// What it is called here.
        case graph(FoundGraph)
    }

    /// A bucket whose credentials this device has.
    struct KnownBucket {
        let remote: RemoteOptions
        /// Nil until the bucket has answered.
        var graphs: [FoundGraph]?
        var problem: String?
    }

    struct Joined: Equatable {
        let directory: URL
        /// A warning about its place, and what came of turning on the sync service.
        let note: String?
    }

    /// The steps after the first one, which shows the known buckets, or asks for the storage.
    var path: [Step] = [] {
        didSet {
            forget()
            // The user went back.
            if path.count < oldValue.count { stop() }
        }
    }
    /// Nil until this has looked which ones there are.
    private(set) var known: [KnownBucket]?
    private(set) var found: [FoundGraph] = []
    /// Where `found` was found.
    private(set) var remote = RemoteOptions.empty
    /// What the list says if it is empty.
    var nothingFound: String {
        "There are no graphs here. "
            + (remote.remote.prefixAdvice.map { "\($0)." } ?? "Check the bucket and the prefix.")
    }
    private(set) var isWorking = false
    private(set) var problem: String?
    /// Whether this device lacks the graph's key, so that its code is asked for.
    private(set) var isKeyMissing = false
    private(set) var joined: Joined?

    @ObservationIgnored private let context: ServiceContext
    @ObservationIgnored private let startService: @MainActor () async -> String?
    @ObservationIgnored private(set) var task: Task<Void, Never>?

    init(
        context: ServiceContext = .app,
        startService: @escaping @MainActor () async -> String? = SyncServiceStart.turnOn
    ) {
        self.context = context
        self.startService = startService
    }

    /// The access key id that is stored for a bucket.
    func accessKeyID(for remote: RemoteOptions) throws -> String? { try context.accessKeyID(for: remote) }

    /// Looks for the graphs in each bucket whose credentials this device has, so that the user needs to
    /// type nothing. A second look shows what the first one has found until it is done.
    func lookInKnownBuckets() async {
        do {
            known = try context.knownBuckets().map { remote in
                known?.first { $0.remote == remote } ?? KnownBucket(remote: remote)
            }
        } catch {
            (known, problem) = ([], describe(error))
        }
        let remotes = (known ?? []).map(\.remote)
        // At the same time, so that one that doesn't answer holds up no other.
        await withTaskGroup { group in
            for remote in remotes {
                group.addTask { [context] in
                    do {
                        return (remote, Result<_, any Error>.success(
                            try await Self.graphs(in: remote, .init(), context)))
                    } catch {
                        return (remote, .failure(error))
                    }
                }
            }
            for await (remote, answer) in group {
                if Task.isCancelled { return }
                guard let index = known?.firstIndex(where: { $0.remote == remote }) else { continue }
                switch answer {
                case .success(let graphs): known?[index] = KnownBucket(remote: remote, graphs: graphs)
                case .failure(let error):
                    known?[index].problem = SyncAdvice.app.adapted(
                        describe(error), of: AppGraphs.directory)
                }
            }
        }
    }

    /// Looks for the graphs in the storage. Credentials that were entered are stored if it accepts them.
    func look(in remote: RemoteOptions, _ entry: CredentialsEntry) {
        self.remote = remote
        run { [self] in
            try remote.checkEndpoint()
            let graphs = try await Self.graphs(in: remote, entry, context)
            try Task.checkCancellation()
            found = graphs
            path.append(.graphs)
        }
    }

    /// - Parameter parent: where the graph's directory is created.
    /// - Parameter code: the graph's key code, or an empty text.
    func join(_ graph: FoundGraph, as name: String, in parent: URL, code: String) {
        run(at: AppGraphs.url(named: name, in: parent)) { [self] in
            let directory = try AppGraphs.validated(name, in: parent)
            let losses = try await Self.join(
                graph, at: directory, code: code.isEmpty ? nil : code, context
            ).map { SyncAdvice.app.adapted($0, of: directory) }
            let notes = ([context.places.warning(for: directory)] + losses + [await startService()])
                .compactMap(\.self)
            joined = Joined(directory: directory, note: notes.isEmpty ? nil : notes.joined(separator: "\n\n"))
        }
    }

    /// Gives up what goes on. A graph that was created just now stays, and is joined.
    func stop() { task?.cancel() }

    @concurrent private nonisolated static func graphs(
        in remote: RemoteOptions, _ entry: CredentialsEntry, _ context: ServiceContext
    ) async throws -> [FoundGraph] {
        if !entry.isEmpty(for: remote) {
            try await context.saveCredentials(
                for: remote, accessKeyID: entry.accessKeyID(for: remote), secret: entry.secret)
        }
        return try await GraphJoin(from: remote, context).graphsAndBelow()
    }

    @concurrent private nonisolated static func join(
        _ graph: FoundGraph, at directory: URL, code: String?, _ context: ServiceContext
    ) async throws -> [String] {
        try await GraphJoin(from: graph.remote, context).join(graph.graph, at: directory, code: code)
            .losses
    }

    private func forget() { (problem, isKeyMissing) = (nil, false) }

    /// - Parameter directory: of the graph that errors are about.
    private func run(at directory: URL = AppGraphs.directory, _ work: @escaping () async throws -> Void) {
        guard !isWorking else { return }
        isWorking = true
        problem = nil
        task = Task {
            do {
                try await work()
            } catch {
                if !Task.isCancelled {
                    if case SyncSetupError.keyNotHere = error { isKeyMissing = true }
                    problem = SyncAdvice.app.adapted(describe(error), of: directory)
                    // there are no sync settings without a graph, but fields for them
                    if case ServiceError.noCredentials = error {
                        problem = problem?.replacing(
                            "“Credentials” in the sync settings stores them", with: "enter them under “Credentials”")
                    }
                    // That text helps a graph that has synced there.
                    if case ObjectStoreError.folderMissing(let path) = error {
                        problem = """
                            There is no bucket in \(path), or it is a copy without the file .lock. Check the \
                            endpoint and the bucket, or connect the drive that it is on, and try again \
                            (bucket-folder-missing)
                            """
                    }
                }
            }
            isWorking = false
        }
    }
}
