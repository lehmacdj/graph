//
//  GraphSyncStatusTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/26/26.
//

import Foundation
import GraphLogStore
import GraphStore
import GraphSync
@testable import Nodal
import SyncService
import Testing

@MainActor
@Suite struct GraphSyncStatusTests {
    let directory = FileManager.default.temporaryDirectory
        .appending(path: "GraphSyncStatusTests-\(UUID().uuidString)", directoryHint: .isDirectory)
    let store: LogStore
    let configuration: ConfigurationFile

    init() async throws {
        let graph = directory.appending(path: "g", directoryHint: .isDirectory)
        store = try await LogGraphRepository.createGraph(at: graph, options: .app)
        configuration = ConfigurationFile(url: directory.appending(path: "service/config.json"))
    }

    private func eventually(
        _ status: GraphSyncStatus, _ comment: Comment, _ holds: (GraphSyncStatus) -> Bool
    ) async throws {
        let end = ContinuousClock.now + .seconds(20)
        while !holds(status), ContinuousClock.now < end { try await Task.sleep(for: .milliseconds(20)) }
        #expect(holds(status), comment)
    }

    @Test func followsTheDatabaseAndTheConfiguration() async throws {
        let status = GraphSyncStatus(store: store, configuration: configuration)
        try await eventually(status, "a local graph") { $0.state?.isSynced == false }
        #expect(status.problem == nil)

        // as the engine records it, in another program
        let other = try LogStore(at: store.directory, options: .app)
        try await other.setLastErrors(["no network (test)"])
        try await eventually(status, "the error") { $0.state?.lastError == "no network (test)" }

        let graph = try await store.graphID()
        let since = Date(timeIntervalSince1970: 1_700_000_000)
        try configuration.change {
            $0.set(GraphConfiguration(
                directory: store.directory.path,
                ConfiguredGraph(
                    graph, remote: RemoteOptions(endpoint: "file:///b", bucket: "b", prefix: "p"),
                    pausedSince: since)))
        }
        try await eventually(status, "the pause") { $0.state?.pausedSince == since }
    }

    /// An engine that stops writes nothing.
    @Test func noticesThatTheEngineStops() async throws {
        let remote = RemoteOptions(endpoint: "file:///b", bucket: "b", prefix: "p")
        _ = try await SyncSetup(remote: remote.remote, keys: InMemoryGraphKeyStore())
            .add(store, to: InMemoryObjectStore())
        let graph = try await store.graphID()
        try configuration.change {
            $0.set(GraphConfiguration(
                directory: store.directory.path, ConfiguredGraph(graph, remote: remote)))
        }
        var engine: EngineLock? = try await .acquire(graph: store.directory)
        let status = GraphSyncStatus(
            store: store, configuration: configuration, patience: .milliseconds(50))
        try await eventually(status, "it runs") { $0.state?.isRunning == true }
        #expect(status.state?.problems(of: store.directory, advice: .app) == [])
        withExtendedLifetime(engine) {}
        engine = nil
        try await eventually(status, "it stopped") { $0.state?.isRunning == false }
        #expect(status.state?.problems(of: store.directory, advice: .app).map(\.code)
            == ["sync-service-not-running"])
    }

    /// An engine that starts writes nothing if it gets no further than the one before.
    @Test func noticesThatTheEngineStarts() async throws {
        let remote = RemoteOptions(
            endpoint: directory.appending(path: "remote").absoluteString, bucket: "b", prefix: "p")
        let keys = InMemoryGraphKeyStore()
        _ = try await SyncSetup(remote: remote.remote, keys: keys).add(store, to: InMemoryObjectStore())
        let graph = try await store.graphID()
        var other = remote
        other.prefix = "other"
        try configuration.change { [other] in
            $0.set(GraphConfiguration(
                directory: store.directory.path, ConfiguredGraph(graph, remote: other)))
        }
        let service = EmbeddedService(
            configuration: configuration, keys: keys, credentials: InMemoryCredentialStore(),
            options: .app, deviceName: { "test" }, program: "test")
        let status = GraphSyncStatus(
            store: store, configuration: configuration, patience: .milliseconds(50))
        await service.start().value
        try await eventually(status, "the problem") {
            $0.state?.lastError?.contains("(remote-changed)") == true
        }
        await service.stop().value
        try await eventually(status, "it stopped") { $0.state?.isRunning == false }
        await service.start().value
        try await eventually(status, "it runs again") { $0.state?.isRunning == true }
        await service.stop().value
    }

    @Test func keepsTheLastStateIfItCantBeRead() async throws {
        let status = GraphSyncStatus(store: store, configuration: configuration)
        try await eventually(status, "the state") { $0.state != nil }
        try FileManager.default.createDirectory(
            at: configuration.url.deletingLastPathComponent(), withIntermediateDirectories: true)
        try Data("{".utf8).write(to: configuration.url)
        try await store.setLastErrors(["something"])
        try await eventually(status, "the problem") { $0.problem?.contains("(unusable-file)") == true }
        #expect(status.state?.lastError == nil)
    }
}
