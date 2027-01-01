//
//  DataDownload.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/26/26.
//

import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore
import GraphSync
import SyncService

/// Where getting a file that isn't on this device stands.
enum DataDownload: Equatable, Sendable {
    case coming
    /// It can't come for now. It is still asked for, so it can come later.
    case failed(DataProblem)
    case arrived
}

/// Asks the sync engine, in whatever program that runs, for files that aren't on this device
/// (docs/storage-sync/blobs.md, Wants and pins).
struct DataDownloads: Sendable {
    let store: LogStore
    let configuration: ConfigurationFile
    /// How long a file may take before the user is told that it does.
    var patience = Duration.seconds(30)
    /// How long the graph may have no engine, since another one can take over or is starting.
    var handOver = Duration.seconds(2)

    /// Asks for the file, and says how that stands each time it changes, until the file is here.
    func follow(_ hash: ContentHash) -> AsyncStream<DataDownload> {
        AsyncStream { continuation in
            let task = Task {
                await follow(hash) { continuation.yield($0) }
                continuation.finish()
            }
            continuation.onTermination = { _ in task.cancel() }
        }
    }

    private func follow(_ hash: ContentHash, _ tell: (DataDownload) -> Void) async {
        // whatever comes while the state is read is one reason to read it again
        let (news, new) = AsyncStream.makeStream(of: Void.self, bufferingPolicy: .bufferingNewest(1))
        // both are subscribed before the file is asked for, so that no change is missed
        let configurationChanges = DarwinNotification.observe(ConfigurationFile.changedNotification)
        let changes = await store.changes()
        await withTaskGroup(of: Void.self) { group in
            group.addTask { for await _ in changes { new.yield() } }
            group.addTask { for await _ in configurationChanges { new.yield() } }
            func lookAgain(after time: Duration) {
                group.addTask {
                    try? await Task.sleep(for: time)
                    new.yield()
                }
            }

            var asked: ContinuousClock.Instant?
            var engineMissing: ContinuousClock.Instant?
            var latest: DataDownload?
            // an engine that stops writes nothing
            var engine: Task<Void, Never>?
            defer { engine?.cancel() }
            new.yield()
            for await _ in news {
                var state = DataDownload.coming
                do {
                    if asked == nil {
                        try await store.want(hash)
                        asked = .now
                        lookAgain(after: patience)
                    }
                    let (known, hasEngine) = try await look(hash)
                    if let known {
                        state = known
                    } else if hasEngine {
                        // renewed at each look, since this can be another engine than before
                        engine?.cancel()
                        engine = Task { [directory = store.directory] in
                            try? await EngineLock.waitUntilFree(graph: directory)
                            if !Task.isCancelled { new.yield() }
                        }
                        engineMissing = nil
                        if let asked, .now - asked >= patience { state = .failed(Self.takesLong) }
                    } else if let missing = engineMissing {
                        if .now - missing >= handOver { state = .failed(Self.noEngine) }
                    } else {
                        engineMissing = .now
                        lookAgain(after: handOver)
                    }
                } catch LogStoreError.blobMissing(let hash) {
                    state = .failed(DataProblem(
                        "The data's file is missing from this device or damaged, and the graph isn't synced, "
                            + "so there is nowhere to download it from (\(LogStoreError.blobMissing(hash)))"))
                } catch {
                    state = .failed(DataProblem(inApp(describe(error))))
                }
                if Task.isCancelled { break }
                if state != latest { tell(state) }
                latest = state
                if state == .arrived { break }
            }
            group.cancelAll()
        }
    }

    /// What the database and the configuration say, and otherwise whether an engine runs.
    private func look(_ hash: ContentHash) async throws -> (DataDownload?, hasEngine: Bool) {
        guard let want = try await store.want(for: hash), want.reasons.contains(.client) else {
            return (.arrived, false)
        }
        let configuration = try configuration.load(), path = store.directory.path
        let entry = configuration.graph(directory: path)?.graph
        if let entry, entry.isPaused {
            return (.failed(Self.paused), false)
        }
        if let entry, entry.isStopped {
            return (.failed(Self.inRecovery), false)
        }
        if let error = want.error { return (.failed(problem(error)), false) }
        if try EngineLock.isHeld(graph: store.directory) { return (nil, true) }
        if let entry = configuration.unreadable(directory: path) {
            return (.failed(Self.unreadable(entry)), false)
        }
        return (entry == nil ? .failed(Self.notConfigured) : nil, false)
    }

    // MARK: Texts

    /// The engine's texts name commands of `ge`.
    private func inApp(_ text: String) -> String {
        SyncAdvice.app.adapted(text, of: store.directory)
    }

    private func problem(_ error: String) -> DataProblem {
        // with a file here that can't be read, this device can be the one that has the data
        if error.contains("(blob-not-in-remote)"), !error.contains("(unreadable-blob)") {
            return DataProblem(
                "This data isn't in the bucket: no device has uploaded it yet, or it was lost there. "
                    + "It can be shown here once a device that has it has uploaded it (blob-not-in-remote)",
                .waits)
        }
        return DataProblem(
            "The data can't be downloaded now. \(inApp(error))",
            GraphSyncState.isPassing(error) ? .waits : .broken)
    }
    private static let paused = DataProblem(
        "This data isn't on this device, and syncing this graph is paused. "
            + "It is downloaded once syncing resumes (graph-paused)", .notSyncing)
    private static let inRecovery = DataProblem(
        "This data isn't on this device, and syncing this graph waits for the end of a recovery. "
            + "It is downloaded after that (recovery-unfinished)", .notSyncing)
    private static let notConfigured = DataProblem(
        "This data isn't on this device, and syncing this graph isn't set up here, "
            + "so it can't be downloaded (not-configured)", .notSyncing)
    private static func unreadable(_ entry: UnreadableEntry) -> DataProblem {
        DataProblem(
            "This data isn't on this device, and it can't be downloaded, since the sync configuration has "
                + "an entry for this graph that can't be read: \(entry.reason) (unreadable-entry)",
            .notSyncing)
    }
    private static let noEngine = DataProblem(
        "This data isn't on this device, and sync isn't running. "
            + "It is downloaded once sync runs again\(SyncAdvice.app.serviceStart) "
            + "(sync-service-not-running)", .waits)
    #if targetEnvironment(macCatalyst)
    private static let goesOn = "goes on"
    #else
    private static let goesOn = "goes on while this app is open"
    #endif
    private static let takesLong = DataProblem(
        "The data hasn't arrived yet. The download \(goesOn), and the data is shown when it is here "
            + "(blob-download-timeout)", .waits)
}
