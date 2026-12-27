//
//  EmbeddedServiceTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/26/26.
//

import Foundation
import GraphLog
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

    /// Data that is only on another device shows when it comes, and until then why it doesn't.
    @Test func downloadsWhatTheUserLooksAt() async throws {
        let (first, firstFile, firstGraph) = service("first"), (second, secondFile, secondGraph) = service("second")
        let bucket = try remote.objectStore { throw CancellationError() }
        let setup = SyncSetup(remote: remote.remote, keys: keys)
        let one = try await LogGraphRepository.createGraph(at: firstGraph, options: .app)
        _ = try await setup.add(one, to: bucket)
        try firstFile.change {
            $0.set(GraphConfiguration(directory: firstGraph.path, ConfiguredGraph(remote: remote)))
        }
        let contents = (1...3).map { Data(repeating: $0, count: 3_000) }
        var nodes: [Nodal.NID] = []
        for content in contents {
            let data = try one.content(content)
            let node = try await one.edit {
                let node = try $0.createNode()
                try $0.setData(data, of: node)
                return node
            }
            nodes.append(Nodal.NID(representation: node.text)!)
        }
        let longText = String(repeating: "long ", count: 500)
        try await one.edit { [from = NodeID(nodes[0].representation)!, to = NodeID(nodes[1].representation)!] in
            try $0.insertEdge(from: from, .text(longText), to: to)
        }
        first.start()
        try await eventually("the first device has sent all") { try await one.unsentChanges().count == 0 }
        await first.stop().value

        let two = try await setup.join(one.graphID(), at: secondGraph, in: bucket, options: .app)
        let repository = await LogGraphRepository(store: two, configuration: secondFile)
        func configure(pausedSince: Date?) throws {
            try secondFile.change {
                $0.set(GraphConfiguration(
                    directory: secondGraph.path, ConfiguredGraph(remote: remote, pausedSince: pausedSince)))
            }
        }
        // the changes, without their files
        try configure(pausedSince: nil)
        second.start()
        try await eventually("the second device has the history") {
            let hasHistory = try await two.historyProgress() == nil
            let (here, there) = (try await two.nodes().count, try await one.nodes().count)
            return hasHistory && here == there
        }
        await second.stop().value
        try FileManager.default.removeItem(at: secondFile.url)
        func follow(_ nid: Nodal.NID) async -> Recorder<NeededData> {
            await Recorder(repository) { try $0.fetch(nid: nid, dataNeed: .needDataEvenIfRemote).data }
        }
        func waitForProblem(_ code: String, _ recorder: Recorder<NeededData>) async throws {
            _ = try await recorder.value(code) {
                if case .unavailable(_, let problem) = $0 { problem.description.contains("(\(code))") } else { false }
            }
        }
        let label = await Recorder(repository) { [node = nodes[0]] in
            try $0.fetch(nid: node, dataNeed: .dataNotNeeded).outgoing.keys.first
        }
        _ = try await label.value("a label without its text") { $0?.missingText != nil }
        let data = await follow(nodes[0])
        // a version of data in a conflict
        let hash = try #require(try one.content(contents[2]).hash)
        let version = DataConflict.Version(
            content: .content(hash: hash, size: 3_000, inline: nil), device: "first", written: .now)
        // looking at the conflict downloads nothing
        var isIdle = false
        for await update in await repository.dataUpdates(of: version, downloading: false) {
            if case .idle = update { isIdle = true } else { Issue.record("not idle") }
        }
        #expect(isIdle)
        #expect(try await two.want(for: hash) == nil)
        let versionUpdates = await repository.dataUpdates(of: version, downloading: true)
        try await waitForProblem("not-configured", data)
        try configure(pausedSince: .now)
        try await waitForProblem("graph-paused", data)
        try configure(pausedSince: nil)
        try await waitForProblem("sync-service-not-running", data)
        second.start()
        _ = try await data.value("the data, without asking again") { [contents] in $0.loaded?.data == contents[0] }
        _ = try await label.value("its text") { $0?.text == longText }
        // it ends with the data, after the problems
        var kinds: [DataProblem.Kind] = [], versionData: Data?
        for await update in versionUpdates {
            if case .failed(let error) = update { kinds.append(try #require(error as? DataProblem).kind) }
            versionData = update.loaded
        }
        #expect(versionData == contents[2])
        #expect(kinds == [.notSyncing, .notSyncing, .waits])

        // One that the bucket lacks comes when it is there and the user tries again.
        let objects = directory.appending(path: "buckets/b"), aside = directory.appending(path: "aside")
        try FileManager.default.createDirectory(at: aside, withIntermediateDirectories: true)
        let files = try FileManager.default.contentsOfDirectory(atPath: objects.path)
            .filter { $0.contains("%2Fblobs%2F") }
        // the data of three nodes, and the label's text
        #expect(files.count == 4)
        func move(from: URL, to: URL) throws {
            for file in files {
                try FileManager.default.moveItem(at: from.appending(path: file), to: to.appending(path: file))
            }
        }
        try move(from: objects, to: aside)
        let missing = await follow(nodes[1])
        try await waitForProblem("blob-not-in-remote", missing)
        try move(from: aside, to: objects)
        await repository.retryData(of: nodes[1])
        _ = try await missing.value("the data") { [contents] in $0.loaded?.data == contents[1] }

        await second.stop().value
    }

    /// Of a graph that only this device has, no file can come.
    @Test func localGraphHasNothingToDownload() async throws {
        let (_, file, graph) = service("only")
        let store = try await LogGraphRepository.createGraph(at: graph, options: .app)
        var states: [DataDownload] = []
        let hash = try #require(try store.content(Data(repeating: 1, count: 3_000)).hash)
        for await state in DataDownloads(store: store, configuration: file).follow(hash) {
            states.append(state)
            break
        }
        guard case .failed(let problem)? = states.first else { return #expect(Bool(false), "\(states)") }
        #expect(problem.description.contains("isn't synced"))
    }
}
