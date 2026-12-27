//
//  EmbeddedServiceTests.swift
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

/// GraphKit's tests run the same on a Mac; this shows that it works on iOS.
@MainActor
@Suite struct EmbeddedServiceTests {
    let directory = FileManager.default.temporaryDirectory
        .appending(path: "EmbeddedServiceTests-\(UUID().uuidString)", directoryHint: .isDirectory)
    let keys = InMemoryGraphKeyStore()

    private var remote: RemoteOptions {
        RemoteOptions(endpoint: directory.appending(path: "buckets").absoluteString, bucket: "b", prefix: "p")
    }

    private func service(_ device: String) -> (EmbeddedService, ConfigurationFile, graph: URL) {
        let support = directory.appending(path: device, directoryHint: .isDirectory)
        let configuration = ConfigurationFile(url: support.appending(path: "service/config.json"), base: support)
        let service = EmbeddedService(
            configuration: configuration, keys: keys, credentials: InMemoryCredentialStore(), options: .app,
            deviceName: { device }, program: "Nodal (test)")
        return (service, configuration, support.appending(path: "g", directoryHint: .isDirectory))
    }

    private func eventually(_ comment: Comment, _ holds: @MainActor () async throws -> Bool) async throws {
        let end = ContinuousClock.now + .seconds(30)
        while ContinuousClock.now < end {
            if try await holds() { return }
            try await Task.sleep(for: .milliseconds(100))
        }
        #expect(try await holds(), comment)
    }

    @Test func syncsTwoDevicesThroughAFolder() async throws {
        let (first, firstFile, firstGraph) = service("first"), (second, secondFile, secondGraph) = service("second")
        let bucket = try remote.objectStore { throw CancellationError() }
        let setup = SyncSetup(remote: remote.remote, keys: keys)

        let one = try await LogGraphRepository.createGraph(at: firstGraph, options: .app)
        _ = try await setup.add(one, to: bucket)
        try firstFile.change {
            $0.set(GraphConfiguration(directory: firstGraph.path, ConfiguredGraph(remote: remote)))
        }
        let status = GraphSyncStatus(store: one, configuration: firstFile)
        first.start()
        try await eventually("the first device has sent all") {
            status.state?.unsent == 0 && status.state?.lastSynced != nil
        }

        let node = try await one.edit { try $0.createNode() }
        await first.stop().value
        let two = try await setup.join(one.graphID(), at: secondGraph, in: bucket, options: .app)
        try secondFile.change {
            $0.set(GraphConfiguration(directory: secondGraph.path, ConfiguredGraph(remote: remote)))
        }
        second.start()
        try await eventually("the second device has the last edit") {
            let hasHistory = try await two.historyProgress() == nil
            let hasNode = try await two.nodeExists(node)
            return hasHistory && hasNode
        }
        await second.stop().value
        #expect(status.state?.lastError == nil && status.problem == nil)
    }
}
