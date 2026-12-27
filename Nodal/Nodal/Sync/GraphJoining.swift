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
/// (docs/storage-sync-next/commands-and-configuration.md, Settings in the app). Nothing is created
/// before the last step. After it, whatever engine syncs the graph reads the history, also if the app was
/// closed meanwhile.
@MainActor
@Observable
final class GraphJoining {
    enum Step: Hashable {
        /// Which of those in the storage.
        case graphs
        /// What it is called here.
        case graph(GraphID)
    }

    struct Joined: Equatable {
        let directory: URL
        /// A warning about its place, and what came of turning on the sync service.
        let note: String?
    }

    /// The steps after the storage.
    var path: [Step] = [] {
        didSet { forget() }
    }
    private(set) var found: [GraphID] = []
    private(set) var isWorking = false
    private(set) var problem: String?
    /// Whether this device lacks the graph's key, so that its code is asked for.
    private(set) var isKeyMissing = false
    private(set) var joined: Joined?

    @ObservationIgnored private let context: ServiceContext
    @ObservationIgnored private let startService: @MainActor () async -> String?
    @ObservationIgnored private var remote = RemoteOptions.empty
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

    /// Looks for the graphs in the storage. Credentials that were entered are stored if it accepts them.
    func look(in remote: RemoteOptions, _ entry: CredentialsEntry) {
        self.remote = remote
        run { [self] in
            try remote.checkEndpoint()
            let graphs = try await Self.graphs(in: remote, entry, context)
            try Task.checkCancellation()
            found = graphs
            path = [.graphs]
        }
    }

    /// - Parameter parent: where the graph's directory is created.
    /// - Parameter code: the graph's key code, or an empty text.
    func join(_ graph: GraphID, as name: String, in parent: URL, code: String) {
        run(at: AppGraphs.url(named: name, in: parent)) { [self] in
            let directory = try AppGraphs.validated(name, in: parent)
            let lostStops = try await Self.join(
                graph, in: remote, at: directory, code: code.isEmpty ? nil : code, context
            ).map { SyncAdvice.app.adapted($0, of: directory) }
            let notes = [context.places.warning(for: directory), lostStops, await startService()]
                .compactMap(\.self)
            joined = Joined(directory: directory, note: notes.isEmpty ? nil : notes.joined(separator: "\n\n"))
        }
    }

    /// Gives up what goes on. A graph that was created just now stays, and is joined.
    func stop() { task?.cancel() }

    @concurrent private nonisolated static func graphs(
        in remote: RemoteOptions, _ entry: CredentialsEntry, _ context: ServiceContext
    ) async throws -> [GraphID] {
        if !entry.isEmpty(for: remote) {
            try await context.saveAcceptedCredentials(
                for: remote, accessKeyID: entry.accessKeyID(for: remote), secret: entry.secret)
        }
        return try await GraphJoin(from: remote, context).graphs()
    }

    @concurrent private nonisolated static func join(
        _ graph: GraphID, in remote: RemoteOptions, at directory: URL, code: String?,
        _ context: ServiceContext
    ) async throws -> String? {
        try await GraphJoin(from: remote, context).join(graph, at: directory, code: code).lostStops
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
                }
            }
            isWorking = false
        }
    }
}
