//
//  GraphSyncStatusTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/26/26.
//

import Foundation
@testable import GraphLogStore
import GraphStore
import GraphSync
@testable import Nodal
import SyncService
import Testing
import UIKit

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

    private var context: ServiceContext {
        ServiceContext(
            configuration: configuration, workingDirectory: directory, keys: InMemoryGraphKeyStore(),
            credentials: InMemoryCredentialStore())
    }

    @Test func followsTheDatabaseAndTheConfiguration() async throws {
        let status = GraphSyncStatus(store: store, context: context)
        try await eventually("a local graph") { status.state?.isSynced == false }
        #expect(status.problem == nil)

        // as the engine records it, in another program
        let other = try LogStore(at: store.directory, options: .app)
        try await other.recordLook(began: 2_000)
        try await eventually("the look") { status.state?.lastLook == Date(timeIntervalSince1970: 2) }
        try await other.setLastErrors(["no network (test)"])
        try await eventually("the error") { status.state?.lastError == "no network (test)" }

        let graph = try await store.graphID()
        let since = Date(timeIntervalSince1970: 1_700_000_000)
        try configuration.change {
            $0.set(GraphConfiguration(
                directory: store.directory.path,
                ConfiguredGraph(
                    graph, remote: RemoteOptions(endpoint: "file:///b", bucket: "b", prefix: "p"),
                    pausedSince: since)))
        }
        try await eventually("the pause") { status.state?.pausedSince == since }
    }

    /// Whoever shows more reads the whole log for it, so the engine's progress is no reason.
    @Test func asksForDetailsOnlyIfTheyMayHaveChanged() async throws {
        let status = GraphSyncStatus(store: store, context: context)
        try await eventually("the first state") { status.revision == 1 }
        let other = try LogStore(at: store.directory, options: .app)
        for look in 1...3 {
            try await other.setActivity(EngineActivity(nextTry: Int64(look)))
            try await other.recordLook(began: Int64(look) * 1_000)
            try await eventually("the look") {
                status.state?.lastLook == Date(timeIntervalSince1970: Double(look))
            }
        }
        #expect(status.revision == 1)
        try await other.write { _ = try $0.createNode() }
        try await eventually("the change") { status.revision == 2 }
        try await other.setLastErrors(["no network (test)"])
        try await eventually("the error") { status.revision == 3 }
    }

    /// A graph that syncs, without an engine.
    private func configure() async throws {
        let remote = RemoteOptions(endpoint: "file:///b", bucket: "b", prefix: "p")
        _ = try await SyncSetup(remote: remote.remote, keys: InMemoryGraphKeyStore())
            .add(store, to: InMemoryObjectStore())
        let graph = try await store.graphID()
        try configuration.change {
            $0.set(GraphConfiguration(
                directory: store.directory.path, ConfiguredGraph(graph, remote: remote)))
        }
    }

    /// An engine that stops writes nothing.
    @Test func noticesThatTheEngineStops() async throws {
        try await configure()
        var engine: EngineLock? = try await .acquire(graph: store.directory)
        let status = GraphSyncStatus(
            store: store, context: context, patience: .milliseconds(50))
        try await eventually("it runs") { status.state?.isRunning == true }
        #expect(status.state?.problems(of: store.directory, advice: .app) == [])
        withExtendedLifetime(engine) {}
        engine = nil
        try await eventually("it stopped") { status.state?.isRunning == false }
        #expect(status.state?.problems(of: store.directory, advice: .app).map(\.code)
            == ["sync-service-not-running"])
    }

    /// As when the app was just opened.
    @Test func anEngineThatIsStartingIsNotMissing() async throws {
        try await configure()
        let status = GraphSyncStatus(store: store, context: context, patience: .seconds(3))
        try await Task.sleep(for: .milliseconds(300))
        #expect(status.state == nil)
        let engine = try await EngineLock.acquire(graph: store.directory)
        try await eventually("the first state") { status.state != nil }
        #expect(status.state?.isRunning == true)
        withExtendedLifetime(engine) {}
    }

    /// iOS lets no engine run then. The app would come back with a warning that is over at once.
    @Test func anAppInTheBackgroundMissesNoEngine() async throws {
        try await configure()
        var engine: EngineLock? = try await .acquire(graph: store.directory)
        let status = GraphSyncStatus(
            store: store, context: context, patience: .milliseconds(50))
        try await eventually("it runs") { status.state?.isRunning == true }
        status.isInBackground = true
        withExtendedLifetime(engine) {}
        engine = nil
        try await Task.sleep(for: .milliseconds(500))
        #expect(status.state?.isRunning == true)
        status.isInBackground = false
        try await eventually("it is missing") { status.state?.isRunning == false }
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
            store: store, context: context, patience: .milliseconds(50))
        await service.start().value
        try await eventually("the problem") {
            status.state?.lastError?.contains("(remote-changed)") == true
        }
        await service.stop().value
        try await eventually("it stopped") { status.state?.isRunning == false }
        await service.start().value
        try await eventually("it runs again") { status.state?.isRunning == true }
        await service.stop().value
    }

    @Test func hasASymbolForEachState() {
        func indicator(_ entry: ConfiguredGraph? = nil, _ change: (inout GraphSyncState) -> Void) -> SyncIndicator {
            var state = GraphSyncState(entry)
            (state.isConfigured, state.isRunning, state.lastLook) = (true, true, .now)
            change(&state)
            let problems = state.problems(of: directory, advice: .app)
            let indicator = SyncIndicator(state, problems: problems)
            #expect((indicator == .upToDate) == state.line(problems).hasPrefix("Up to date"))
            return indicator
        }
        let offline = "offline (NSURLErrorDomain -1009)"

        #expect(SyncIndicator(nil, problems: []) == .unknown)
        #expect(SyncIndicator(nil, problems: [], isReadable: false) == .needsHelp)
        #expect(indicator { $0.isSynced = false } == .onlyHere)
        #expect(indicator { ($0.isSynced, $0.isRebuilding) = (false, true) } == .active)
        #expect(indicator { _ in } == .upToDate)
        #expect(indicator { ($0.lastLook, $0.lastSynced) = (nil, .now) } == .upToDate)
        // an empty graph before the first look
        #expect(indicator { ($0.lastLook, $0.unsent) = (nil, 0) } == .active)
        #expect(indicator { $0.unsent = 2 } == .active)
        #expect(indicator { $0.history = HistoryProgress(read: 1, total: 2) } == .active)
        #expect(indicator { ($0.repair, $0.lastSynced) = (.reading, .now) } == .active)
        #expect(indicator { $0.missing = 1 } == .waits)
        #expect(indicator { ($0.lastErrors, $0.unsent) = ([offline], 2) } == .waits)
        #expect(indicator { ($0.pausedSince, $0.isRunning) = (.now, false) } == .waits)
        #expect(indicator { $0.isRunning = false } == .needsHelp)
        #expect(indicator { $0.lastErrors = [offline, "refused (HTTP 403)"] } == .needsHelp)
        // news keeps nothing from syncing, and a notice of damage does
        #expect(indicator { $0.notices = ["applied after update: x"] } == .upToDate)
        #expect(indicator { ($0.notices, $0.unsent) = (["applied after update: x"], 1) } == .active)
        #expect(indicator { $0.notices = ["file missing: x"] } == .needsHelp)
        let held = EngineActivity.Held(changes: 1, files: 1, size: 340_000_000)
        #expect(indicator { ($0.unsent, $0.activity.held) = (1, held) } == .waits)
        #expect(indicator { ($0.unsent, $0.activity.held) = (2, held) } == .active)

        #expect(Set(SyncIndicator.allCases.map(\.symbol)).count == SyncIndicator.allCases.count)
        for indicator in SyncIndicator.allCases {
            #expect(UIImage(systemName: indicator.symbol) != nil, "\(indicator.symbol)")
        }
    }

    /// What the user opens in Low Power Mode doesn't keep the screen on for all files.
    @Test func whetherAllFilesAreAwaited() {
        var state = GraphSyncState(nil)
        #expect(!state.isWaitingForAllFiles)
        state.keepsAllFiles = true
        #expect(state.isWaitingForAllFiles)
        state.activity.waitingForWiFi = 1
        #expect(state.isWaitingForAllFiles)
        state.activity.waitingForPower = 1
        #expect(!state.isWaitingForAllFiles)
    }

    @Test func listsTheFilesOnTheirWay() {
        typealias Row = EngineActivity.Row
        func file(_ hash: String) -> EngineActivity.File {
            .init(hash: hash, size: .init(done: 120_000_000, all: 800_000_000))
        }
        func rows(_ activity: EngineActivity) -> [Row] { activity.rows(names: ["a": "video"]) }
        let video = Row(id: "Sendinga", title: "Sending video", progress: "120 of 800 MB")

        #expect(rows(.init()) == [])
        #expect(rows(.init(sending: .init(done: 0, all: 1, large: [file("a")]))) == [video])
        #expect(rows(.init(waitingForWiFi: 12))
            == [Row(id: "Waiting", title: "Waiting for Wi-Fi", progress: "12 files")])
        #expect(rows(.init(waitingForPower: 1))
            == [Row(id: "Waiting", title: "Waiting in Low Power Mode", progress: "1 file")])
        #expect(rows(.init(waitingForWiFi: 12, waitingForPower: 12))
            == [Row(id: "Waiting", title: "Waiting for Wi-Fi, in Low Power Mode", progress: "12 files")])
        #expect(
            rows(
                .init(
                    sending: .init(done: 4, all: 12, large: [file("a")]),
                    receiving: .init(done: 0, all: 1, large: [file("b")]))) == [
                Row(id: "Sending", title: "Sending files", progress: "4 of 12"), video,
                Row(id: "Receivingb", title: "Receiving a file", progress: "120 of 800 MB"),
            ])
    }

    @Test func keepsTheLastStateIfItCantBeRead() async throws {
        let status = GraphSyncStatus(store: store, context: context)
        try await eventually("the state") { status.state != nil }
        try FileManager.default.createDirectory(
            at: configuration.url.deletingLastPathComponent(), withIntermediateDirectories: true)
        try Data("{".utf8).write(to: configuration.url)
        try await store.setLastErrors(["something"])
        try await eventually("the problem") { status.problem?.contains("(unusable-file)") == true }
        #expect(status.state?.lastError == nil)
        try FileManager.default.removeItem(at: configuration.url)
        DarwinNotification.post(ConfigurationFile.changedNotification)
        try await eventually("no problem") { status.problem == nil }
        #expect(status.state?.lastError == "something")
    }
}
