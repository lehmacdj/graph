import Foundation
import GraphEncryption
@testable import GraphLogStore
import GraphStore
@testable import GraphSync
@testable import SyncService
import Synchronization
import Testing

extension LogStore {
    /// As in a database that hasn't recorded which key its graph has.
    fileprivate func forgetKey() async throws {
        try await transaction(by: .engine) {
            try db.run("DELETE FROM sync_state WHERE key = ?", [SyncStateKey.key])
        }
    }

    /// As after a move, which the entry doesn't say.
    fileprivate func leadElsewhere() async throws {
        try await transaction(by: .engine) {
            var remote = try #require(try tables.remote(SyncStateKey.remote))
            remote.prefix = "elsewhere"
            try tables.setRemote(SyncStateKey.remote, remote)
        }
    }
}

/// What the app does otherwise than `ge sync`, whose tests are in SyncCommandTests.swift.
@Suite struct GraphActionsTests {
    /// What an action said and asked, as the app gets it.
    private final class Dialog: Sendable {
        let said = Mutex<[String]>([])
        let asked = Mutex<[String]>([])
        /// Those of the last question.
        let choices = Mutex<[String]>([])
        let choice: Int?

        init(choice: Int? = 0) { self.choice = choice }

        func actions(_ store: LogStore, on mac: Mac) -> GraphActions {
            var context = mac.context
            context.output = { [self] text in said.withLock { $0.append(text) } }
            context.errorOutput = context.output
            context.showProgress = { _ in }
            context.confirm = { [self] text, offered in
                asked.withLock { $0.append(text) }
                choices.withLock { $0 = offered }
                return choice
            }
            context.handlesSignals = false
            context.advice = .app
            return GraphActions(store, context)
        }
    }

    /// A device of which the system says this, with a bucket that isn't in a directory.
    private func mac(_ conditions: DeviceConditions) -> (Mac, RemoteOptions) {
        let bucket = InMemoryObjectStore()
        let mac = Mac {
            $0.conditions = { AsyncStream { $0.yield(conditions) } }
            $0.bucket = { _, _ in bucket }
        }
        return (mac, RemoteOptions(endpoint: "https://e.example", bucket: "b", prefix: "p"))
    }

    private func remote(_ mac: Mac, prefix: String = "p") -> RemoteOptions {
        RemoteOptions(endpoint: mac.bucketURL.absoluteString, bucket: "b", prefix: prefix)
    }

    @Test func configuresAndMoves() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let dialog = Dialog()
        let actions = dialog.actions(store, on: mac)
        try await actions.configure(remote(mac))
        #expect(try await store.syncState().remote == mac.place)
        #expect(dialog.said.withLock { $0.last?.contains("“Join a synced graph…”") } == true)
        // The same place again changes only the entry.
        var other = remote(mac)
        other.region = "x"
        try await actions.configure(other)
        #expect(try mac.configuration.load().graph(directory: mac.path("g"))?.region == "x")
        #expect(dialog.asked.withLock { $0 } == [])

        try await mac.whileServing {
            try await eventually("the first sync") {
                try await !store.syncState().isFirstSyncPending
            }
            try await actions.configure(remote(mac, prefix: "q"))
        }
        #expect(dialog.asked.withLock { $0.count } == 1)
        #expect(dialog.asked.withLock { $0.first?.contains("The move makes it sync with") } == true)
        #expect(try mac.configuration.load().graph(directory: mac.path("g"))?.prefix == "q")
    }

    /// The sync service merges the graph while the user is asked whether to go on without that. The
    /// answer isn't about what is here now.
    @Test func addComesTooLate() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        try await Dialog().actions(store, on: mac).configure(remote(mac))
        let state = try await store.syncState()
        var asking = ConfiguredGraph(testGraph, remote: remote(mac, prefix: "q"))
        asking.origin = GraphOrigin(
            .merge(key: KeyID(uncheckedBytes: Data(repeating: 1, count: 16))),
            from: state.place, to: asking.place, device: state.device)
        let request = GraphConfiguration(directory: mac.path("g"), asking)
        try mac.configuration.change { $0.graphs = [request] }

        var context = mac.context
        context.output = { _ in }
        context.confirm = { _, _ in
            let entry = mac.configuration.entry(directory: mac.path("g"))
            let step = try? await entry.finishRequest(of: store, as: request.graph)
            return step != nil && step?.failure == nil ? 0 : nil
        }
        await #expect(throws: RecoveryError.placeChanged(store.directory)) {
            try await GraphActions(store, context).add(remote(mac))
        }
        #expect(try await store.syncState().place == asking.place)
        asking.origin = nil
        #expect(try mac.configuration.load().graphs.map(\.graph) == [asking])
    }

    /// A backup from before a merge is here. No engine can look at its bucket, so it doesn't move
    /// from there, but the user can say that it is to sync as a graph of its own.
    @Test func configuresAnotherGraphThanTheEntry() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let dialog = Dialog()
        let actions = dialog.actions(store, on: mac)
        try await actions.configure(remote(mac))
        try await store.endFirstSync()
        try mac.configuration.change { ($0.graphs[0].graphID, $0.graphs[0].prefix) = (testGraph, "q") }
        try await actions.configure(remote(mac, prefix: "r"))
        #expect(dialog.asked.withLock { $0.count } == 1)
        let graph = try await store.graphID()
        #expect(try mac.configuration.load().graphs.map(\.graph)
            == [ConfiguredGraph(graph, remote: remote(mac, prefix: "r"))])
        #expect(try await store.syncState().remote == mac.place)
    }

    /// The app has no commands and options, but the same ways out.
    @Test func namesWhatTheAppHasForAnotherBucket() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let dialog = Dialog(choice: nil)
        let actions = dialog.actions(store, on: mac)
        let old = remote(mac), new = remote(mac, prefix: "q")
        try await actions.configure(old)
        // As by `ge sync add`, or in a backup from before a move.
        try mac.configuration.change { $0.graphs[0].prefix = new.prefix }
        await #expect(throws: ServiceError.declined) { try await actions.repair() }
        // The graph isn't configured any more, and "Enable sync" gets the new bucket.
        try mac.configuration.change { $0.graphs = [] }
        try await actions.configure(new)
        let question = try #require(dialog.asked.withLock { $0.first })
        let warning = try #require(
            dialog.said.withLock { $0.first { $0.contains("(remote-changed)") } })
        #expect(warning.contains("“Repair the bucket” in the sync settings moves this copy too"))
        let advice = try #require(dialog.said.withLock { $0.last { $0.contains("To look in") } })
        for text in [question, warning + advice].map({ SyncAdvice.app.adapted($0, of: store.directory) }) {
            #expect(!text.contains("ge sync") && !text.contains("--"), "\(text)")
            #expect(!text.contains("Enable sync"), "\(text)")
            #expect(!text.contains("<graph id>") && !text.contains(".."), "\(text)")
            #expect(text.contains("“Change the storage” in the sync settings with \(old.remote)"), "\(text)")
            #expect(text.contains("again with \(new.remote)"), "\(text)")
        }
    }

    @Test func doesNothingWithoutAYes() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let dialog = Dialog(choice: nil)
        let actions = dialog.actions(store, on: mac)
        try await actions.configure(remote(mac))
        await #expect(throws: ServiceError.declined) { try await actions.keepAllFiles(true) }
        #expect(dialog.asked.withLock { $0 } == ["This device has every file of \(mac.path("g"))"])
        #expect(try await !store.keepsAllFiles())
        try await Dialog().actions(store, on: mac).keepAllFiles(true)
        #expect(try await store.keepsAllFiles())
    }

    /// On a metered connection and in Low Power Mode, the user chooses whether the files wait. `ge` only
    /// says that they do.
    @Test(arguments: [
        (
            DeviceConditions(isMetered: true),
            "This device is on mobile data, a hotspot or in Low Data Mode, so they wait for Wi-Fi",
            ["Wait for Wi-Fi", "Load over mobile data now"]
        ),
        (
            DeviceConditions(isMetered: false, savesPower: true),
            "Low Power Mode is on, so they wait until it is off or this device is plugged in",
            ["Wait", "Load now, also over mobile data"]
        ),
        (
            DeviceConditions(isMetered: true, savesPower: true),
            "This device is on mobile data, a hotspot or in Low Data Mode, and in Low Power Mode, so they "
                + "wait until it is on Wi-Fi, and plugged in or out of Low Power Mode",
            ["Wait", "Load over mobile data now"]
        ),
    ])
    func allFilesThatWait(
        conditions: DeviceConditions, reason: String, choices: [String]
    ) async throws {
        let (mac, remote) = mac(conditions)
        let store = try await mac.create("g")
        let content = try store.content(Data(repeating: 1, count: 1_500_000))
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        try await Dialog().actions(store, on: mac).configure(remote)
        try FileManager.default.removeItem(at: store.blobs.url(for: content.hash!))
        let text = "To be downloaded: 1 file (1.5 MB)\n\(reason). Files that you open still load"
        for choice in [nil, 0, 1] as [Int?] {
            let dialog = Dialog(choice: choice)
            try? await dialog.actions(store, on: mac).keepAllFiles(true)
            #expect(dialog.asked.withLock { $0 } == [text])
            #expect(dialog.choices.withLock { $0 } == choices)
            #expect(try await store.keepsAllFiles() == (choice != nil))
            #expect(try await (store.loadingAnywhere() != nil) == (choice == 1))
        }
        let said = try await mac.run(["all-files", "g", "on"]).text
        #expect(said.hasPrefix(text + "\n"), "\(said)")
        #expect(try await store.loadingAnywhere() == nil)
    }

    /// Without a connection, the engine waits by itself, and nobody can say for which one. A bucket in
    /// a directory needs none.
    @Test(arguments: [(nil, false), (true, true)])
    func allFilesWithoutAConnection(isMetered: Bool?, isDirectory: Bool) async throws {
        let (mac, far) = mac(DeviceConditions(isMetered: isMetered, savesPower: true))
        let store = try await mac.create("g")
        let content = try store.content(Data(repeating: 1, count: 1_500_000))
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        try await Dialog().actions(store, on: mac).configure(isDirectory ? remote(mac) : far)
        try FileManager.default.removeItem(at: store.blobs.url(for: content.hash!))
        let dialog = Dialog()
        try await dialog.actions(store, on: mac).keepAllFiles(true)
        #expect(dialog.asked.withLock { $0 } == ["To be downloaded: 1 file (1.5 MB)"])
        #expect(dialog.choices.withLock { $0 } == ["Go on"])
        #expect(try await store.keepsAllFiles())
        #expect(try await store.loadingAnywhere() == nil)
        #expect(try await !mac.run(["all-files", "g", "on"]).text.contains("so they wait"))
    }

    @Test func allFilesThatDoNotFit() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let content = try store.content(Data(repeating: 1, count: 1_500_000))
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        try await Dialog().actions(store, on: mac).configure(remote(mac))
        try FileManager.default.removeItem(at: store.blobs.url(for: content.hash!))
        let files = "To be downloaded: 1 file (1.5 MB)"
        for (space, warning) in [
            (1_500_000, ""),
            (1_499_999, "\nThey don't all fit: the disk has 1 GB free, and 1 GB of it is left alone. "
                + "The download stops there, and goes on by itself once there is more space "
                + "(not-enough-space)"),
        ] {
            var options = LogStore.Options.test
            options.availableSpace = { _ in LogStore.spaceLeftFree + Int64(space) }
            let dialog = Dialog()
            try await dialog.actions(try LogStore(at: store.directory, options: options), on: mac)
                .keepAllFiles(true)
            #expect(dialog.asked.withLock { $0 } == [files + warning])
            #expect(try await store.keepsAllFiles())
        }
    }

    @Test func showsTheKeyCode() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let actions = Dialog().actions(store, on: mac)
        await #expect(throws: LogStoreError.notSynced) { try await actions.keyCode() }
        try await actions.configure(remote(mac))
        let state = try await store.syncState()
        let key = try GraphKey(code: try await actions.keyCode())
        #expect(GraphKeys(graph: state.graph, key: key).id == state.key)

        let elsewhere = Mac(bucketOf: mac, keys: InMemoryGraphKeyStore())
        await #expect(throws: ServiceError.keyNotHere) {
            try await Dialog().actions(store, on: elsewhere).keyCode()
        }
    }

    /// A device without the key of a synced graph: a copy of one that another device syncs.
    private func copyWithoutKey() async throws -> (
        Mac, LogStore, InMemoryGraphKeyStore, code: String
    ) {
        let mac = Mac(), keys = InMemoryGraphKeyStore(), other = Mac(bucketOf: mac, keys: keys)
        let store = try await mac.create("g")
        let actions = Dialog().actions(store, on: mac)
        try await actions.configure(remote(mac))
        try await mac.whileServing {
            try await eventually("everything is sent") {
                try await store.unsentChanges().count == 0
            }
        }
        try FileManager.default.copyItem(atPath: mac.path("g"), toPath: other.path("g"))
        let copy = try other.store("g")
        try await Dialog().actions(copy, on: other).add(remote(mac))
        return (other, copy, keys, try await actions.keyCode())
    }

    /// Without the bucket, since the database says which key it is.
    @Test func takesTheKeyCodeOfAGraphThatIsHere() async throws {
        let (mac, store, keys, code) = try await copyWithoutKey()
        let graph = try await store.graphID(), dialog = Dialog()
        var offline = mac.context
        offline.bucket = { _, _ in throw ServiceError.needsRemote("nobody may ask the bucket") }
        offline.output = { text in dialog.said.withLock { $0.append(text) } }
        offline.errorOutput = offline.output
        let actions = GraphActions(store, offline)
        for (entered, expected) in [
            (try GraphKey.random().code, "(wrong-graph-key)"),
            (String(code.dropLast()), "57 letters and digits"),
        ] {
            await #expect { try await actions.enterKeyCode(entered) } throws: {
                describe($0).contains(expected) && !describe($0).contains(entered)
            }
            #expect(await keys.items(of: graph).isEmpty)
        }
        try await mac.whileServing {
            try await eventually("the engine needs the key") {
                try await store.notices().contains { $0.contains("(key-needed)") }
            }
            try await actions.enterKeyCode(
                " " + code.uppercased().replacing("-", with: "-\n") + "\r\n")
            let end = ContinuousClock.now + .seconds(20)
            // The action itself tells the engine, so nothing else may here.
            while try await !store.notices().isEmpty, ContinuousClock.now < end {
                try await Task.sleep(for: .milliseconds(20))
            }
            #expect(try await store.notices().isEmpty)
        }
        #expect(await keys.items(of: graph).keys.map(\.self) == [try await store.syncState().key])
        #expect(dialog.said.withLock { $0 } == ["This device has the key of the graph now"])
    }

    /// Then only the bucket says which one it is.
    @Test func takesTheKeyCodeWithoutARecordedKey() async throws {
        let (mac, store, keys, code) = try await copyWithoutKey()
        let graph = try await store.graphID()
        try await store.forgetKey()
        #expect(try await store.syncState().key == nil)
        let actions = Dialog().actions(store, on: mac)
        for (entered, expected) in [
            (try GraphKey.random().code, "(wrong-graph-key)"), ("x", "(invalid-key-code)"),
        ] {
            await #expect { try await actions.enterKeyCode(entered) } throws: {
                describe($0).contains(expected)
            }
            #expect(await keys.items(of: graph).isEmpty)
        }
        // What is no key code never gets to the bucket.
        var offline = mac.context
        offline.bucket = { _, _ in throw ServiceError.needsRemote("nobody may ask the bucket") }
        await #expect { try await GraphActions(store, offline).enterKeyCode("x") } throws: {
            describe($0).contains("(invalid-key-code)")
        }
        // Without a bucket in the entry, there is nobody to ask.
        let written = try Data(contentsOf: mac.configuration.url)
        try changeEntry(in: mac.configuration.url) { $0["bucket"] = nil }
        await #expect { try await actions.enterKeyCode(code) } throws: {
            describe($0).contains("since it has no bucket") && describe($0).contains("(unreadable-entry)")
        }
        try written.write(to: mac.configuration.url)
        let told = Mutex(0)
        var context = mac.context
        context.tellService = { told.withLock { $0 += 1 } }
        try await GraphActions(store, context).enterKeyCode(code)
        #expect(told.withLock { $0 } == 1)
        #expect(await keys.items(of: graph).count == 1)
    }

    /// No engine would send the request to retire the device, so nobody is asked for a yes.
    @Test func retiresOnlyWhileTheGraphSyncs() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let dialog = Dialog(choice: nil)
        let actions = dialog.actions(store, on: mac)
        try await actions.configure(remote(mac))
        try await store.run(
            """
            INSERT INTO device (device, name, count, read_to)
            VALUES (x'\(String(repeating: "02", count: 16))', 'phone', 0, 0)
            """)
        let state = try await store.syncState()
        let entry = try #require(try mac.configuration.load().graph(directory: mac.path("g"))?.graph)
        var moving = ConfiguredGraph(state.graph, remote: remote(mac, prefix: "q"))
        moving.origin = GraphOrigin(
            .move, from: state.place, to: moving.place, device: state.device)
        var merging = moving
        merging.origin?.kind = .merge(key: KeyID(uncheckedBytes: Data(repeating: 1, count: 16)))
        var paused = entry
        paused.pausedSince = .distantPast
        var recovering = entry
        recovering.recoveries = [RecoveryMark(.rebuild)]
        for (now, code) in [
            (moving, "(move-pending)"), (merging, "(move-pending)"), (paused, "(graph-paused)"),
            (recovering, "(recovery-unfinished)"),
        ] {
            try mac.configuration.change {
                $0.graphs = [GraphConfiguration(directory: mac.path("g"), now)]
            }
            await #expect { try await actions.retire("phone") } throws: {
                describe($0).contains(code)
            }
            #expect(dialog.asked.withLock { $0 } == [])
        }
        try mac.configuration.change {
            $0.graphs = [GraphConfiguration(directory: mac.path("g"), entry)]
        }
        await #expect(throws: (any Error).self) { try await actions.retire("phone") }
        #expect(dialog.asked.withLock { $0.count } == 1)
    }

    /// Somebody changes the entry or moves the database after the repair has looked at them. The
    /// request would then go to a place that nobody asked for.
    @Test(arguments: ["(move-pending)", "(graph-paused)", "entry", "database"])
    func repairLooksAgainAtThePlace(_ what: String) async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        try await Dialog().actions(store, on: mac).configure(remote(mac))
        // The first sync begins as a repair.
        try await store.run("DELETE FROM sync_state WHERE key LIKE 'repair%'")
        let state = try await store.syncState()
        var entry = try #require(try mac.configuration.load().graph(directory: mac.path("g"))?.graph)
        switch what {
        case "(move-pending)":
            entry.remote = remote(mac, prefix: "q")
            entry.origin = GraphOrigin(
                .move, from: state.place, to: entry.place, device: state.device)
        case "(graph-paused)": entry.pausedSince = .distantPast
        case "entry": entry.remote = remote(mac, prefix: "q")
        default: break
        }
        let changed = GraphConfiguration(directory: mac.path("g"), entry)
        var context = mac.context
        // The warning of another region comes between the two looks.
        let warnings = Mutex(0)
        context.errorOutput = { _ in
            warnings.withLock { $0 += 1 }
            if what == "database" {
                let isDone = DispatchSemaphore(value: 0)
                Task.detached {
                    try? await store.leadElsewhere()
                    isDone.signal()
                }
                isDone.wait()
            } else {
                try? mac.configuration.change { $0.graphs = [changed] }
            }
        }
        context.confirm = { _, _ in nil }
        var given = remote(mac)
        given.region = "x"
        await #expect { try await GraphActions(store, context).repair(given) } throws: {
            what.hasPrefix("(") ? describe($0).contains(what)
                : $0 as? RecoveryError == .placeChanged(store.directory)
        }
        #expect(warnings.withLock { $0 } == 1)
        #expect(try await store.syncState().repair == nil)
    }

    /// The graph syncs with the target already, but somebody has changed its entry since. That is
    /// what the user has to know.
    @Test func mergeNamesAnEntryThatLeadsElsewhere() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let actions = Dialog().actions(store, on: mac)
        try await actions.configure(remote(mac))
        try await mac.whileServing {
            try await eventually("the first sync") {
                try await !store.syncState().isFirstSyncPending
            }
        }
        let graph = try await store.graphID()
        await #expect { try await actions.merge(into: graph, remote: remote(mac)) } throws: {
            describe($0).contains("(already-that-graph)")
        }
        try mac.configuration.change {
            $0.graphs = [
                GraphConfiguration(
                    directory: mac.path("g"),
                    ConfiguredGraph(graph, remote: remote(mac, prefix: "q")))
            ]
        }
        await #expect { try await actions.merge(into: graph, remote: remote(mac)) } throws: {
            describe($0).contains("(remote-changed)")
        }
    }

    /// For the check of the key code fields by hand (README.md), with `KEYLESS_GRAPH`: a graph
    /// that lacks its key, and a bucket with a graph whose key this device lacks.
    @Test(.enabled(if: ProcessInfo.processInfo.environment["KEYLESS_GRAPH"] != nil))
    func leavesAGraphWithoutItsKey() async throws {
        let place = URL(
            filePath: ProcessInfo.processInfo.environment["KEYLESS_GRAPH"]!, directoryHint: .isDirectory)
        let (mac, store, _, _) = try await copyWithoutKey()
        try await store.addNotice(.keyNeeded, "\(KeyProblem.needed)")
        try FileManager.default.copyItem(at: mac.bucketURL, to: place.appending(path: "remote"))
        try FileManager.default.copyItem(at: store.directory, to: place.appending(path: "g"))
        print("The graph is \(try await store.graphID().hex)")
    }

    /// Without signals, a cancellation of the task cuts short what an action waits for.
    @Test func canBeCancelled() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let actions = Dialog().actions(store, on: mac)
        try await actions.configure(remote(mac))
        // An engine that doesn't end.
        let engine = try await EngineLock.acquire(graph: store.directory)
        defer { withExtendedLifetime(engine) {} }
        let pause = Task { try await actions.pause() }
        try await eventually("the pause") {
            try mac.configuration.load().graph(directory: mac.path("g"))?.isPaused == true
        }
        pause.cancel()
        let error = await #expect(throws: (any Error).self) { try await pause.value }
        #expect(error.map(describe)?.contains("paused") == true)
    }

    /// Whatever it does then, the user has ended it, which is no failure.
    @Test func cancellationIsNoFailure() async throws {
        let isCutShort = Mutex(false)
        let mac = Mac {
            $0.bucket = { remote, credentials in
                if isCutShort.withLock({ $0 }) { withUnsafeCurrentTask { $0?.cancel() } }
                return try remote.objectStore(credentials: credentials)
            }
        }
        let store = try await mac.create("g")
        let actions = Dialog().actions(store, on: mac)
        let remote = remote(mac)
        func expectNothing(_ work: @escaping @Sendable () async throws -> Void) async {
            await #expect(throws: ServiceError.interrupted("Nothing was changed")) {
                try await Task(operation: work).value
            }
        }
        // While it waited for the configuration, for example.
        await expectNothing {
            withUnsafeCurrentTask { $0?.cancel() }
            try await actions.configure(remote)
        }
        // While it looks into the bucket, where nobody answers.
        let far = RemoteOptions(endpoint: "https://localhost:1", bucket: "b", prefix: "p")
        mac.credentials.save(.init(accessKeyID: "a", secretAccessKey: "s"), for: far.bucketID)
        isCutShort.withLock { $0 = true }
        await expectNothing { try await actions.configure(far) }
        isCutShort.withLock { $0 = false }
        #expect(try await store.mode() == .local)
        #expect(try mac.configuration.load().graphs == [])

        try await actions.configure(remote)
        await expectNothing {
            withUnsafeCurrentTask { $0?.cancel() }
            try await actions.keepAllFiles(true)
        }
        #expect(try await !store.keepsAllFiles())
    }

    /// The app has a small status, which says the rest.
    @Test func statusForTheApp() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        func lines() async throws -> [String] {
            try await GraphStatus.lines(of: mac.path("g"), mac.configuration.load(), mac.context)
        }
        func facts() async throws -> [GraphStatus.Fact] {
            try await GraphStatus.facts(store.syncState(), store.syncStatus())
        }
        #expect(try await lines().contains("not sent: 1 change"))
        #expect(try await facts().map(\.name) == ["log"])
        try await Dialog().actions(store, on: mac).configure(remote(mac))
        #expect(try await lines().contains("engine: not running" + SyncAdvice.ge.serviceStart))
        #expect(try await facts().map(\.name) == ["repair", "log"])

        // The app shows the problems by themselves.
        try await store.run("DELETE FROM change WHERE n = (SELECT max(n) FROM change)")
        let isLoss = { (line: String) in line.hasSuffix("(log-incomplete)") }
        let losses = try await lines().filter(isLoss)
        #expect(losses.count == 1)
        #expect(losses[0].hasPrefix("problem: damage took changes out of the log. `ge sync rebuild "))
        #expect(try await !facts().map(\.description).contains(where: isLoss))
    }

    // MARK: Credentials

    @Test func storesEnteredCredentials() async throws {
        let bucket = InMemoryObjectStore(), told = Mutex(0)
        let mac = Mac {
            $0.bucket = { _, _ in bucket }
            $0.tellService = { told.withLock { $0 += 1 } }
        }
        let remote = RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "p")
        #expect(remote.asksForAccessKeyID)
        await #expect(throws: ServiceError.emptyAccessKeyID) {
            try await mac.context.saveCredentials(for: remote, accessKeyID: " ", secret: "s")
        }
        await #expect(throws: ServiceError.emptySecret) {
            try await mac.context.saveCredentials(for: remote, accessKeyID: "id", secret: "\n")
        }
        #expect(try mac.context.accessKeyID(for: remote) == nil)
        #expect(told.withLock { $0 } == 0)
        try await mac.context.saveCredentials(for: remote, accessKeyID: " id ", secret: " secret\n")
        #expect(try mac.context.accessKeyID(for: remote) == "id")
        #expect(mac.credentials.load(for: remote.bucketID)?.secretAccessKey == "secret")
        #expect(told.withLock { $0 } == 1)
    }

    // MARK: Texts

    private func forcedText(_ directory: URL) -> String {
        var left = DeviceRequest.Left()
        (left.missing, left.check) = (1, .forced)
        left.remote = SyncRemote(endpoint: "https://e", bucket: "b", prefix: "p")
        return DeviceRequest.Outcome.retiredThis(left).text(of: directory)
    }

    private func waiting(
        isRepairing: Bool = false, isListing: Bool = false
    ) -> DeviceRequest.Waiting {
        var waiting = DeviceRequest.Waiting()
        (waiting.isRepairing, waiting.isListing) = (isRepairing, isListing)
        return waiting
    }

    @Test func namesTheSettingsInsteadOfCommands() throws {
        let directory = URL(filePath: "/graphs/my notes", directoryHint: .isDirectory)
        func app(_ error: any Error) -> String {
            SyncAdvice.app.adapted(describe(error), of: directory)
        }
        #expect(app(RecoveryError.notConfigured(directory)).contains("ge sync") == false)
        let missing = app(ServiceError.noCredentials(
            BucketID(endpoint: "https://e", bucket: "a b")))
        #expect(missing == "No credentials for bucket a b are stored on this device. If another "
            + "of your devices has them, iCloud Keychain brings them. Otherwise “Credentials” in "
            + "the sync settings stores them (no-credentials)")
        let graph = GraphID.random()
        let exists = app(GraphAlreadyExists(
            graph: graph, remote: SyncRemote(endpoint: "https://e", bucket: "b", prefix: "p"),
            directory: directory, found: .graph))
        #expect(exists.contains(
            "run “Merge into another graph” in the sync settings (graph id \(graph.hex)). "
                + "Nothing of this copy was sent (graph-already-exists)"))
        #expect(SyncAdvice.app.adapted(
            "Paused '/graphs/my notes' at /graphs/my notes; --force does it", of: directory)
            == "Paused “my notes” at “my notes”; “Retire without sending” does it")
        #expect(app(LogStoreError.listingNeedsUpgrade(directory)).hasSuffix(
            "Update this program and retire the device then, or use “Retire without sending”, which "
                + "says what it couldn't check (upgrade-needed)"))
        let texts = [
            describe(LogStoreError.bucketLacksChanges(2, directory)),
            describe(DeviceRequestError.notSent(
                unsent: 1, files: 0, isRepairing: true, isListing: true, reason: "offline")),
            forcedText(directory), "\(waiting(isRepairing: true))", "\(waiting(isListing: true))",
        ].map { SyncAdvice.app.adapted($0, of: directory) }
        for text in texts {
            #expect(text.contains("“Retire without sending”"), "\(text)")
            #expect(!text.contains("--force") && !text.contains("ge sync"), "\(text)")
        }
        #expect(SyncAdvice.app.adapted("It waits until ge sync resume '/graphs/my notes'", of: directory)
            == "It waits until you choose “Resume” in the sync settings")
        #expect(SyncAdvice.app.adapted(
            "ge sync join --merge '/graphs/my notes' <graph id> --endpoint https://e --bucket b "
                + "--prefix p merges it", of: directory)
            == "“Merge into another graph” in the sync settings merges it")
        for isBucketKnown in [false, true] {
            #expect(SyncAdvice.app.adapted(
                GraphSyncState.addCommand("/graphs/my notes", isBucketKnown: isBucketKnown)
                    + " replaces it", of: directory)
                == "“Enable sync” in the sync settings replaces it")
        }
        let key = GraphKeys(graph: graph, key: try GraphKey.random()).id
        #expect(app(WrongGraphKey(object: "o", found: key, expected: key)).hasSuffix(
            "with “Merge into another graph” in the sync settings. Otherwise, if no other device syncs "
                + "with this bucket and you need nothing that is in it, delete the object o "
                + "(wrong-graph-key)"))
        #expect(SyncAdvice.app.adapted("It waits until `ge sync resume '/graphs/my notes'`", of: directory)
            == "It waits until you choose “Resume” in the sync settings")
        #expect(SyncAdvice.app.adapted(
            "`ge sync join --merge '/graphs/my notes' 0a1b --endpoint https://e --bucket b --prefix p` "
                + "merges it", of: directory)
            == "“Merge into another graph” in the sync settings (graph id 0a1b) merges it")
        // The app has no action for it.
        let refused = app(LogStoreError.rebuildRefused(
            because: "x (damaged-change)",
            RebuildRefusal(
                directory: "/graphs/my notes", isUnfinished: false, isDamage: true,
                hasLostChanges: false, isSynced: true, canSync: true)))
        #expect(refused.contains(
            "In a terminal, ge makes a new graph of all that can still be read, and says how to go on, "
                + "also if that is nothing, by its command sync rebuild --into. If the sync service still syncs this "
                + "graph, “Repair the bucket” in the sync settings is shorter"), "\(refused)")
        let damaged = GraphStoreError.sqlite(code: 11, message: "x", context: "")
        #expect(app(damaged) == "the graph's database is damaged; keep it. “Rebuild this graph” in the "
            + "sync settings repairs it, or says what helps (sqlite-error 11: x)")
        // A rebuild that refuses doesn't send anybody to a rebuild.
        let because = describe(LogStoreError.refusedRebuild(of: "/graphs/my notes", because: damaged))
        #expect(because.hasSuffix(
            "The reason: the graph's database is damaged; keep it (sqlite-error 11: x)"), "\(because)")
        // As on an iPhone.
        func closed(canSync: Bool) -> String {
            SyncAdvice.app.adapted(
                RebuildRefusal(
                    directory: "/graphs/my notes", isUnfinished: false, isDamage: true,
                    hasLostChanges: false, isSynced: true, canSync: canSync, isClosed: !canSync
                ).description, of: directory, hasTerminal: false)
        }
        #expect(closed(canSync: false) == """
            The graph can't be opened. Keep the graph “my notes”. Nothing repairs the damage in place, \
            and a backup lacks what was edited since it was made. This app can't make a new graph of \
            what can still be read yet, so don't delete the app: that deletes its graphs too. “Join a \
            synced graph…” in the list of graphs joins the graph again beside it, under another name, \
            but that lacks what isn't uploaded
            """)
        #expect(closed(canSync: true).contains("""
            deletes its graphs too. If this graph still syncs, “Repair the bucket” in the sync settings \
            sends what only this device has, as far as it finds it and can read it. “Join a synced
            """.replacing("\n", with: "")))
        let command = "`ge sync resume '/graphs/my notes'` does it"
        #expect(SyncAdvice.ge.adapted(command, of: directory) == command)
    }

    /// Not everything that `ge sync` names by a command is in "Status", or in the sync settings at all.
    @Test func saysWhereTheAppHasIt() {
        let directory = URL(filePath: "/graphs/my notes", directoryHint: .isDirectory)
        func app(_ text: String) -> String { SyncAdvice.app.adapted(text, of: directory) }
        #expect(app("or at once after `ge sync now '/graphs/my notes'`")
            == "or at once after “Look now” behind the cloud symbol in the toolbar")
        #expect(app(LogStoreError.deviceNotFound("x").description)
            == "This graph has no device with the id or name x. “Devices” in the sync settings lists its "
                + "devices, and an id needs at least its first 6 digits (device-not-found)")
        #expect(app(LogStoreError.ownDevice.description)
            == "This is the device itself. To retire it, run “Retire this device” in the sync settings "
                + "(own-device)")
        #expect(app("Its old id 0a1b2c isn't retired. `ge sync retire '/graphs/my notes' 0a1b2c` does that")
            == "Its old id 0a1b2c isn't retired. “Retire” in the sync settings does that")
        #expect(app("\(RecoveryError.placeChanged(directory))")
            == "Another program has changed meanwhile which graph or bucket “my notes” syncs with, so "
                + "nothing was changed. The sync settings show it (configuration-changed)")
        let graph = GraphID.random(), remote = SyncRemote(endpoint: "https://e", bucket: "b", prefix: "p")
        #expect(app("\(SyncSetupError.graphNotFound(graph, remote))").hasPrefix(
            "Graph \(graph.hex) has nothing at \(remote) (graph-not-found): check the id (the sync settings "
                + "of a device that syncs it show it), or wait for"))
        #expect(app("ge sync status on the device that wrote them says when everything is sent")
            == "The sync settings of the device that wrote them say when everything is sent")
        #expect(app(ServiceError.nothingToForget("/graphs/my notes").description)
            == "The sync configuration has nothing for “my notes”, so there is nothing to forget "
                + "(not-configured)")
        #expect(app(ServiceError.endpointWithQuery.description).hasSuffix(
            "If that was a shared access signature (SAS) of Azure, enter it under “Credentials” "
                + "(endpoint-with-query)"))
        #expect(app(ServiceError.stoppedWaiting(problem: "x").description).hasPrefix(
            "Nothing has got on for a while, so this app stopped waiting."))
        let origin = GraphOrigin(
            .move, from: GraphPlace(graph, remote),
            to: GraphPlace(graph, SyncRemote(endpoint: "https://e", bucket: "c", prefix: "p")), device: .random())
        #expect(app("\(RecoveryError.movePendingElsewhere(directory, path: "/graphs/old", origin))").hasSuffix(
            "with the place that it was to leave. Move the directory back if nothing is at /graphs/old now "
                + "(move-pending)"))
        var entry = ConfiguredGraph(graph, remote: RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "p"))
        entry.origin = origin
        #expect(app(ServiceError.noGraphOfEntry(GraphConfiguration(directory: "/graphs/my notes", entry)).description)
            .contains("If the directory was moved, move it back, or open the graph where it is now and choose "
                + "“Enable sync” in the sync settings, which says how to go on there. If the graph was deleted "
                + "on purpose, “Forget” in the list of graphs removes"))
        #expect(app(ServiceError.secretAsAccessKeyID.description).hasSuffix(
            "Leave it out, and enter the SAS under “Credentials” (secret-as-access-key-id)"))
    }

    /// There, the app itself syncs.
    @Test func namesNoServiceOnIOS() {
        let directory = URL(filePath: "/graphs/my notes", directoryHint: .isDirectory)
        func app(_ text: String, hasTerminal: Bool = false) -> String {
            SyncAdvice.app.adapted(text, of: directory, hasTerminal: hasTerminal)
        }
        #expect(app("The sync service keeps every file", hasTerminal: true)
            == "The sync service keeps every file")
        var waiting = DeviceRequest.Waiting()
        waiting.hasAsked = true
        let status = "`ge sync status '/graphs/my notes'`"
        for (text, onIOS) in [
            ("\(waiting)", "Waiting until that is done"),
            ("Waiting for the sync service to begin the merge", "Waiting for the merge to begin"),
            ("The repair goes on when the sync service runs, and \(status) shows how far it is",
                "The repair goes on while this app is open, and “Status” in the sync settings shows how far it is"),
            (ServiceError.engineNotRunning("/graphs/my notes").description,
                "This app doesn't sync “my notes” now. “Status” in the sync settings says more "
                    + "(sync-service-not-running)"),
            (ServiceError.lookNotEnded("/graphs/my notes").description,
                "The look into the bucket of “my notes” hasn't ended yet. Sync goes on by itself. “Status” in "
                    + "the sync settings says what this app does (look-not-ended)"),
            ("The sync service isn't running. \(status) says more (sync-service-not-running)",
                "Sync isn't running. “Status” in the sync settings says more (sync-service-not-running)"),
            ("\(DeviceRequestError.dropped)",
                "This app didn't carry this out, since another program took the request back or this device "
                    + "slept meanwhile. Try again (request-dropped)"),
            ("\(RecoveryError.firstSyncPending(directory))",
                "The first sync of “my notes” hasn't ended, so it isn't known yet whether the bucket holds "
                    + "another copy of the graph. Let the graph sync first, and then try again "
                    + "(first-sync-pending)"),
            ("\(RecoveryError.notConfigured(directory))",
                "This app has no configuration for “my notes”, so it doesn't sync it. “Enable sync” in the "
                    + "sync settings sets that up (not-configured)"),
            ("Sync isn't running, so nothing can look into the bucket: the sync service is stopped, or the "
                + "graph is paused or not configured (sync-service-not-running)",
                "Sync isn't running, so nothing can look into the bucket. The graph may be paused or not "
                    + "configured (sync-service-not-running)"),
            ("The sync service doesn't say what is in its way", "Nothing says what is in the way"),
            ("can't be read: x. The sync service tries it again by itself, at least once an hour. If",
                "can't be read: x. This app tries it again by itself while it is open. If"),
            ("the sync service had something else to do first (not-looked)",
                "this app had something else to do first (not-looked)"),
            ("The sync service finishes it, and its log has the reason if that takes long",
                "This app finishes it"),
        ] { #expect(app(text) == onIOS) }
    }
}
