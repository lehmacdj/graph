//
//  EmbeddedServiceTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/26/26.
//

import Foundation
import GraphEncryption
import GraphLog
@testable import GraphLogStore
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

    /// Data that is only on another device shows when it comes, and until then why it doesn't.
    @Test(.timeLimit(.minutes(5))) func downloadsWhatTheUserLooksAt() async throws {
        let (first, firstFile, firstGraph) = service("first"), (second, secondFile, secondGraph) = service("second")
        let bucket = try remote.objectStore { throw CancellationError() }
        let setup = SyncSetup(remote: remote.remote, keys: keys)
        let one = try await LogGraphRepository.createGraph(at: firstGraph, options: .app)
        _ = try await setup.add(one, to: bucket)
        let graph = try await one.graphID()
        try firstFile.change {
            $0.set(GraphConfiguration(directory: firstGraph.path, ConfiguredGraph(graph, remote: remote)))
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

        let two = try await setup.create(
            graph, key: try await setup.find(graph, in: bucket), at: secondGraph, options: .app)
        let repository = await LogGraphRepository(store: two, configuration: secondFile)
        func configure(pausedSince: Date?) throws {
            try secondFile.change {
                $0.set(GraphConfiguration(
                    directory: secondGraph.path, ConfiguredGraph(graph, remote: remote, pausedSince: pausedSince)))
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
        try await waitForProblem("not-configured", data)
        try JSONSerialization.data(withJSONObject: ["graphs": [["directory": secondGraph.path]]])
            .write(to: secondFile.url)
        DarwinNotification.post(ConfigurationFile.changedNotification)
        try await waitForProblem("unreadable-entry", data)
        var versionUpdates = await repository.dataUpdates(of: version, downloading: true).makeAsyncIterator()
        var versionData: Data?
        /// The next problem of the version, or nil when its updates end.
        func nextProblem() async throws -> DataProblem? {
            while let update = await versionUpdates.next(isolation: #isolation) {
                versionData = update.loaded?.bytes
                if case .failed(let error) = update { return try #require(error as? DataProblem) }
            }
            return nil
        }
        // Each is waited for, as it is for the node's data: the two are followed apart, and one that
        // looks after a problem is over doesn't show it.
        func expectNextProblem(_ code: String, _ kind: DataProblem.Kind) async throws {
            let problem = try await nextProblem()
            #expect(problem?.kind == kind && problem?.description.contains("(\(code))") == true, "\(code)")
        }
        try await expectNextProblem("unreadable-entry", .notSyncing)
        try configure(pausedSince: .now)
        try await waitForProblem("graph-paused", data)
        try await expectNextProblem("graph-paused", .notSyncing)
        try configure(pausedSince: nil)
        try await waitForProblem("sync-service-not-running", data)
        try await expectNextProblem("sync-service-not-running", .waits)
        second.start()
        _ = try await data.value("the data, without asking again") { [contents] in $0.loaded?.data.bytes == contents[0] }
        _ = try await label.value("its text") { $0?.text == longText }
        // it ends with the data, after the problems
        while let problem = try await nextProblem() { #expect(problem.kind == .waits) }
        #expect(versionData == contents[2])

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
        let wanted = try #require(try one.content(contents[1]).hash)
        await repository.retryData(of: nodes[1], at: two.blobs.url(for: wanted))
        _ = try await missing.value("the data") { [contents] in $0.loaded?.data.bytes == contents[1] }

        await second.stop().value
    }

    /// Above the limit, looking at a node downloads nothing until the user asks, and then goes on also
    /// when the user has left the node.
    @MainActor @Test func largeDataWaitsForTheUser() async throws {
        let (_, file, graph) = service("only")
        let store = try await LogGraphRepository.createGraph(at: graph, options: .app)
        _ = try await SyncSetup(remote: remote.remote, keys: keys)
            .add(store, to: try remote.objectStore { throw CancellationError() })
        let (small, large) = (Nodal.NID.random(), Nodal.NID.random())
        var hashes: [ContentHash] = []
        for (nid, size) in [(small, 3_000), (large, 3_001)] {
            let content = try store.content(Data(repeating: 1, count: size))
            try await store.edit { try $0.setData(content, of: NodeID(nid.representation)!) }
            hashes.append(try #require(content.hash))
            try FileManager.default.removeItem(at: store.blobs.url(for: hashes.last!))
        }
        let repository = await LogGraphRepository(
            store: store, configuration: file, automaticDownloadLimit: 3_000)
        func follow(_ nid: Nodal.NID) async -> Recorder<NeededData> {
            await Recorder(repository) { try $0.fetch(nid: nid, dataNeed: .needDataEvenIfRemote).data }
        }
        let isAskedFor: @Sendable (NeededData) -> Bool = {
            if case .unavailable(_, let problem) = $0 { problem.description.contains("(not-configured)") } else { false }
        }
        _ = try await follow(small).value("the small data asked for", where: isAskedFor)
        #expect(try await store.want(for: hashes[0]) != nil)

        // a tap on its row doesn't ask for it either
        let row = GraphRepositoryTransitionVM(
            graphRepository: repository, sourceNid: small, transition: NodeTransition(transition: "", nid: large),
            timestamp: .loaded(nil), configuredForSection: .other)
        let subscription = Task { await row.subscribe() }
        try await eventually("the row's cloud") { row.thumbnail.loaded == .cloudFile }
        row.fetchThumbnail()
        try await eventually("the row's size") { row.thumbnail.loaded == .largeCloudFile(size: 3_001) }
        subscription.cancel()
        await subscription.value

        do {
            let data = await follow(large)
            _ = try await data.value("the offer") { if case .offered(_, 3_001) = $0 { true } else { false } }
            #expect(try await store.want(for: hashes[1]) == nil)
            #expect(try await repository.dataDescription(of: large) == DataDescription(type: nil, size: 3_001))
            // the user saw the offer of other data, which this node had before
            await repository.retryData(of: large, at: store.blobs.url(for: hashes[0]))
            #expect(try await store.want(for: hashes[1]) == nil)
            await repository.retryData(of: large, at: store.blobs.url(for: hashes[1]))
            _ = try await data.value("the large data asked for", where: isAskedFor)
        }
        // the user left, and comes back, also after the app was started again
        #expect(try await store.want(for: hashes[1])?.reasons == .client)
        let again = await LogGraphRepository(store: store, configuration: file, automaticDownloadLimit: 3_000)
        _ = try await Recorder(again) { try $0.fetch(nid: large, dataNeed: .needDataEvenIfRemote).data }
            .value("the download") {
                if case .offered = $0 { Issue.record("offered again") }
                return isAskedFor($0)
            }
    }

    @Test func openingANodeDownloadsUpTo20MB() async throws {
        let (_, file, graph) = service("only")
        let store = try await LogGraphRepository.createGraph(at: graph, options: .app)
        _ = try await SyncSetup(remote: remote.remote, keys: keys)
            .add(store, to: try remote.objectStore { throw CancellationError() })
        let repository = await LogGraphRepository(store: store, configuration: file)
        for (size, isOffered) in [(20_000_000 as UInt64, false), (20_000_001, true)] {
            let nid = Nodal.NID.random()
            // data that another device has
            let content = DataContent.content(hash: ContentHash(of: Data("\(size)".utf8)), size: size, inline: nil)
            try await store.write { _ = try $0.setData(content, of: NodeID(nid.representation)!) }
            _ = try await Recorder(repository) { try $0.fetch(nid: nid, dataNeed: .needDataEvenIfRemote).data }
                .value("\(size) bytes") {
                    switch $0 {
                    case .offered: isOffered
                    case .unavailable: !isOffered
                    default: false
                    }
                }
        }
    }

    /// The user asks and leaves at once, before anything follows the download.
    @Test func aDownloadThatWasAskedForStays() async throws {
        let (_, file, graph) = service("only")
        let store = try await LogGraphRepository.createGraph(at: graph, options: .app)
        _ = try await SyncSetup(remote: remote.remote, keys: keys)
            .add(store, to: try remote.objectStore { throw CancellationError() })
        let nid = Nodal.NID.random()
        let content = try store.content(Data(repeating: 1, count: 3_001))
        try await store.edit { try $0.setData(content, of: NodeID(nid.representation)!) }
        let url = store.blobs.url(for: try #require(content.hash))
        try FileManager.default.removeItem(at: url)
        let repository = await LogGraphRepository(
            store: store, configuration: file, automaticDownloadLimit: 3_000)
        await repository.retryData(of: nid, at: url)
        #expect(try await store.want(for: #require(content.hash))?.reasons == .client)
    }

    @Test func whatNoBackgroundRefreshMeans() throws {
        #expect(BackgroundRefresh.text(.available, savesPower: false) == nil)
        #expect(BackgroundRefresh.text(.denied, savesPower: true) == nil)
        let denied = try #require(BackgroundRefresh.text(.denied, savesPower: false))
        #expect(denied.contains("turn on Background App Refresh in the Settings app"))
        let restricted = try #require(BackgroundRefresh.text(.restricted, savesPower: false))
        #expect(restricted.contains("Screen Time") && !restricted.contains("turn on"))
    }

    /// A field that was emptied goes back to the name that iOS says.
    @Test func theChosenNameOfThisDevice() {
        let before = DeviceName.chosen
        defer { DeviceName.chosen = before }
        DeviceName.chosen = " Phone of a test\n"
        #expect(DeviceName.chosen == "Phone of a test")
        DeviceName.chosen = " "
        #expect(DeviceName.chosen == nil)
    }

    /// A graph that syncs, the hash of a file that it lacks, and how the download of that stands.
    /// Each time is short, unless the test asks for more patience.
    private func missingFile(
        recoveries: [RecoveryMark] = [], pausedSince: Date? = nil,
        patience: Duration = .milliseconds(500)
    ) async throws -> (LogStore, ContentHash, AsyncStream<DataDownload>) {
        let (_, file, directory) = service("only")
        let store = try await LogGraphRepository.createGraph(at: directory, options: .app)
        _ = try await SyncSetup(remote: remote.remote, keys: keys)
            .add(store, to: try remote.objectStore { throw CancellationError() })
        let graph = try await store.graphID()
        try file.change { [remote] in
            $0.set(GraphConfiguration(
                directory: directory.path,
                ConfiguredGraph(
                    graph, remote: remote, pausedSince: pausedSince, recoveries: recoveries)))
        }
        let content = try store.content(Data(repeating: 1, count: 3_000))
        try await store.edit { _ = try $0.setData(content, of: $0.createNode()) }
        let hash = try #require(content.hash)
        // as after all files were kept and this one was there
        try await store.keepAllFiles(true)
        _ = try await store.pinArrivals(since: PinnedFiles())
        try FileManager.default.removeItem(at: store.blobs.url(for: hash))
        let downloads = DataDownloads(
            store: store, configuration: file, patience: patience,
            handOver: .milliseconds(100))
        return (store, hash, downloads.follow(hash))
    }

    /// The engine is only its lock here, so that the file comes when the test says so.
    @Test(.timeLimit(.minutes(1))) func saysWhatADownloadWaitsFor() async throws {
        let (store, hash, states) = try await missingFile()
        var engine: EngineLock? = try await .acquire(graph: store.directory)
        var problems: [String] = []
        for await state in states {
            switch state {
            case .coming: continue
            case .arrived: problems.append("arrived")
            case .failed(let problem):
                #expect(problem.kind == .waits)
                problems.append(String(problem.description.split(separator: " ").last ?? ""))
                if engine != nil {
                    engine = nil
                } else {
                    // the file stays pinned
                    try await store.fulfil([hash])
                }
            }
        }
        #expect(problems == ["(blob-download-timeout)", "(sync-service-not-running)", "arrived"])
    }

    /// An engine that stops writes nothing, and no time limit ends soon here, so only who watches
    /// this engine learns of it.
    @Test(.timeLimit(.minutes(1))) func noticesThatAnEngineStopsThatCameAfterAPause() async throws {
        let (store, _, states) = try await missingFile(pausedSince: .now, patience: .seconds(3_600))
        let (_, file, _) = service("only")
        var engine: EngineLock?
        var seen: [String] = []
        for await state in states {
            switch state {
            case .arrived: seen.append("arrived")
            case .coming:
                seen.append("coming")
                withExtendedLifetime(engine) {}
                engine = nil
            case .failed(let problem):
                seen.append(String(problem.description.split(separator: " ").last ?? ""))
                if seen.count == 1 {
                    engine = try await .acquire(graph: store.directory)
                    let graph = try await store.graphID()
                    try file.change { [remote] in
                        $0.set(GraphConfiguration(
                            directory: store.directory.path, ConfiguredGraph(graph, remote: remote)))
                    }
                }
            }
            if seen.count == 3 { break }
        }
        #expect(seen == ["(graph-paused)", "coming", "(sync-service-not-running)"])
    }

    /// No engine may sync the graph then, so that one is missing isn't the reason.
    @Test(.timeLimit(.minutes(1))) func aDownloadDuringARecovery() async throws {
        let (_, _, states) = try await missingFile(recoveries: [RecoveryMark(.rebuild)])
        for await state in states {
            guard case .failed(let problem) = state else { continue }
            #expect(problem.kind == .notSyncing)
            #expect(problem.description.hasSuffix("(recovery-unfinished)"), "\(problem)")
            break
        }
    }

    /// Of a graph that only this device has, no file can come.
    @Test(.timeLimit(.minutes(1))) func localGraphHasNothingToDownload() async throws {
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

    @Test(.timeLimit(.minutes(1))) func aFailedDownloadNamesWhatTheAppHas() async throws {
        let (_, file, graph) = service("only")
        let store = try await LogGraphRepository.createGraph(at: graph, options: .app)
        _ = try await SyncSetup(remote: remote.remote, keys: keys)
            .add(store, to: try remote.objectStore { throw CancellationError() })
        let hash = try #require(try store.content(Data(repeating: 1, count: 3_000)).hash)
        var isRecorded = false, isOffline = false
        for await state in DataDownloads(store: store, configuration: file).follow(hash) {
            guard case .failed(let problem) = state else { continue }
            if !isRecorded {
                // As an engine does once the file was asked for.
                try await store.recordFailure(
                    of: hash, "\(BlobDownloadError.damaged(object: "o", reason: "it is too short"))")
                isRecorded = true
                continue
            }
            if isOffline {
                #expect(problem.kind == .waits, "\(problem)")
                break
            }
            #expect(problem.kind == .broken)
            #expect(problem.description
                == "The data can't be downloaded now. The stored copy, o, can't be used: it is "
                + "too short. If the file still opens on another device, delete the object in the bucket, "
                + "then run “Repair the bucket” in the sync settings on that device. Otherwise delete "
                + "nothing (blob-damaged)")
            isOffline = true
            try await store.recordFailure(of: hash, "No connection (NSURLErrorDomain -1009)")
        }
    }

    /// This device may have the only copy, so nobody is told to wait for others.
    @Test(.timeLimit(.minutes(1))) func aFileThatCannotBeReadIsNotOnlyMissing() async throws {
        let (_, file, graph) = service("only")
        let store = try await LogGraphRepository.createGraph(at: graph, options: .app)
        _ = try await SyncSetup(remote: remote.remote, keys: keys)
            .add(store, to: try remote.objectStore { throw CancellationError() })
        let hash = try #require(try store.content(Data(repeating: 1, count: 3_000)).hash)
        var isRecorded = false
        for await state in DataDownloads(store: store, configuration: file).follow(hash) {
            guard case .failed(let problem) = state else { continue }
            if !isRecorded {
                let error = BlobDownloadError.unreadable(
                    path: "/p", reason: "r", remote: "\(BlobDownloadError.notInRemote)")
                try await store.recordFailure(of: hash, "\(error)", isUnusable: true)
                isRecorded = true
                continue
            }
            #expect(problem.description.contains("The file here, /p, can't be read: r."))
            #expect(problem.description.contains("“Repair the bucket” in the sync settings"))
            #expect(!problem.description.contains("once a device that has it has uploaded it"))
            break
        }
    }
}
