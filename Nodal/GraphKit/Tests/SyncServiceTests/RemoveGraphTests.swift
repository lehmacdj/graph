import Foundation
import GraphEncryption
@testable import GraphLogStore
import GraphStore
import GraphSync
import ObjectStoreTesting
@testable import SyncService
import Synchronization
import Testing

extension LogStore {
    fileprivate func loseTheLastButOne() async throws {
        try await transaction(by: .engine) {
            try db.run("DELETE FROM change WHERE n = (SELECT max(n) - 1 FROM change)")
        }
    }
}

@Suite struct RemoveGraphTests {
    /// What a user is asked, and types the name to.
    private final class Questions: Sendable {
        private let asked = Mutex<[String]>([])
        /// What is answered if other choices are offered.
        private let other: NameAnswer?
        private let answer: @Sendable (Int) async -> Bool

        /// - Parameter answer: gets how many were asked before.
        init(other: NameAnswer? = nil, _ answer: @escaping @Sendable (Int) async -> Bool = { _ in true }) {
            (self.other, self.answer) = (other, answer)
        }

        var texts: [String] { asked.withLock { $0 } }
        func ask(_ text: String, _ others: [String]) async -> NameAnswer? {
            let isAgreed = await answer(asked.withLock {
                $0.append(([text] + others).joined(separator: "\n"))
                return $0.count - 1
            })
            return others.isEmpty ? (isAgreed ? .name : nil) : other
        }
    }

    private func remove(
        from mac: Mac, _ questions: Questions = .init(), trash: Trash? = nil,
        onProgress: @escaping @Sendable (String) -> Void = { _ in }
    ) async throws -> String {
        var context = mac.context
        context.trash = trash
        context.showProgress = onProgress
        context.confirmByName = { text, name, others in
            #expect(name == "g")
            return await questions.ask(text, others)
        }
        return try await GraphActions(mac.store("g"), context).remove()
    }

    /// A graph that has sent everything.
    private func synced(
        patience: Duration = .seconds(100), lockPatience: Duration? = nil
    ) async throws -> (Mac, LogStore) {
        let mac = Mac {
            $0.patience = patience
            if let lockPatience { $0.lockPatience = lockPatience }
        }
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        try await mac.whileServing {
            try await eventually { try await store.syncStatus().isEverythingSent }
        }
        #expect(try await store.onlyHere().isNothing)
        return (mac, store)
    }

    private func addFile(_ content: String, to store: LogStore) async throws {
        let data = try store.content(Data(String(repeating: content, count: 1_000).utf8))
        try await store.write { try $0.setData(data, of: $0.createNode()) }
    }

    /// The folders that a removal has left.
    private func hidden(_ mac: Mac) throws -> [String] {
        try FileManager.default.contentsOfDirectory(atPath: mac.root.path).filter { $0.hasPrefix(".removed-") }
    }

    private func markEntry(_ mac: Mac) throws {
        var graph = try mac.configuration.load().graphs[0].graph
        graph.recoveries = [.init(.removal)]
        let entry = GraphConfiguration(directory: mac.path("g"), graph)
        try mac.configuration.change { $0.graphs = [entry] }
    }

    private func isThere(_ path: String) -> Bool { access(path, F_OK) == 0 }

    /// What the app does first when it starts.
    @MainActor private func startAgain(_ mac: Mac) async -> (takenBack: [URL], problems: [String]) {
        let service = EmbeddedService(context: mac.context, graphs: mac.root)
        await service.finishInterrupted().value
        return service.removals
    }

    // MARK: Removing

    /// Nothing is asked then. The other device learns of it, and a new join gets all of it again.
    @Test func removesASyncedGraph() async throws {
        let (mac, store) = try await synced()
        let other = Mac(bucketOf: mac)
        let (graph, device) = (try await store.graphID(), try await store.deviceID())
        let questions = Questions()
        let node = try await store.write { try $0.createNode() }
        let entry = try #require(try mac.configuration.load().graphs.first)
        let text = try await mac.whileServing { try await remove(from: mac, questions) }
        #expect(questions.texts.isEmpty)
        #expect(text == "g is removed from this device. The bucket keeps the graph, and its key and the bucket's "
            + "credentials stay, so you can join it again")
        #expect(!isThere(mac.path("g")))
        #expect(try hidden(mac).isEmpty)
        #expect(try mac.configuration.load().graphs.isEmpty)
        #expect(!isThere(mac.context.cache(of: entry).path))
        #expect(await mac.keys.items(of: graph).count == 1)
        try await other.whileServing {
            let join = try await other.run(["join", "h", graph.hex] + mac.remote)
            #expect(join.status == 0, "\(join.text)")
            let joined = try other.store("h")
            try await eventually { try await joined.view(of: node).exists }
            try await eventually { try await joined.retirement(of: device)?.isRetired == true }
        }
    }

    @Test func asksForTheNameOfALocalGraph() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        let declining = Questions { _ in false }
        await #expect(throws: ServiceError.declined) { try await remove(from: mac, declining) }
        #expect(declining.texts == [
            "g isn't synced, so this may be the only copy of it. If you go on, it is deleted for good.",
        ])
        await #expect(throws: ServiceError.needsConfirmation) {
            try await GraphActions(mac.store("g"), mac.context).remove()
        }
        try await mac.store("g").write { _ = try $0.createNode() }
        #expect(try await remove(from: mac) == "g is removed from this device")
        #expect(!isThere(mac.path("g")))
        #expect(try hidden(mac).isEmpty)
    }

    /// The bucket is away, so this can't be told to others either.
    @Test func asksBeforeItLosesWhatIsntSent() async throws {
        let (mac, store) = try await synced(patience: .seconds(1))
        try FileManager.default.moveItem(at: mac.bucketURL, to: mac.root.appending(path: "away"))
        try await store.write { _ = try $0.createNode() }
        #expect(try await !store.syncStatus().isEverythingSent)
        #expect(try await !store.onlyHere().isNothing)
        try await mac.whileServing {
            try await eventually { try await store.syncState().lastError != nil }
            let declining = Questions { _ in false }
            await #expect(throws: ServiceError.declined) { try await remove(from: mac, declining) }
            let question = try #require(declining.texts.first)
            #expect(question.hasPrefix("1 change is only on this device. The reason: "), "\(question)")
            #expect(question.contains("(bucket-folder-missing)"), "\(question)")
            #expect(question.hasSuffix(". If you go on, what is only here is lost for good."), "\(question)")
            #expect(try await store.unsentChanges().count == 1)
            #expect(try await !store.syncState().isRetired)
            #expect(try mac.configuration.load().graphs.first?.recoveries == [])

            let text = try await remove(from: mac)
            #expect(text.contains("1 change is lost that only it had. "), "\(text)")
            #expect(text.contains("The other devices go on showing this one. Retire it from one of them"))
        }
        #expect(!isThere(mac.path("g")))
        #expect(try hidden(mac).isEmpty)
        #expect(try mac.configuration.load().graphs.isEmpty)
    }

    /// What the bucket does with a file.
    private final class FileBucket: PassingObjectStore {
        enum Answer { case takes, stalls, refuses }
        let memory = InMemoryObjectStore()
        var base: any ObjectStore { memory }
        let answer = Mutex(Answer.takes), begun = Mutex(0), cut = Mutex(0)

        func put(
            _ key: String, _ content: ObjectContent, if condition: WriteCondition,
            onProgress: @escaping @Sendable (Int64) -> Void
        ) async throws -> WriteResult {
            if key.contains("/blobs/") {
                begun.withLock { $0 += 1 }
                while answer.withLock({ $0 }) == .stalls {
                    do { try await Task.sleep(for: .milliseconds(5)) } catch {
                        cut.withLock { $0 += 1 }
                        throw error
                    }
                }
                if answer.withLock({ $0 }) == .refuses {
                    throw ObjectStoreError.http(
                        status: 400, code: "EntityTooLarge", message: "It is too large", request: "PUT x")
                }
            }
            return try await base.put(key, content, if: condition, onProgress: onProgress)
        }

        var files: Int { get async { await memory.keys.count { $0.contains("/blobs/") } } }
    }

    /// A graph on mobile data that has sent everything, where files above 1 kB count as large.
    private func onMobileData(patience: Duration) async throws -> (Mac, LogStore, FileBucket) {
        let bucket = FileBucket()
        let mac = Mac {
            $0.conditions = { AsyncStream { $0.yield(.init(isMetered: true)) } }
            $0.adjustEngine = { $0.largestUnaskedUpload = 1_000 }
            $0.bucket = { _, _ in bucket }
            $0.patience = patience
        }
        let endpoint = "https://e.example"
        mac.credentials.save(
            S3Credentials(accessKeyID: "AK", secretAccessKey: "s1"), for: BucketID(endpoint: endpoint, bucket: "b"))
        let store = try await mac.create("g")
        let added = try await mac.run(["add", "g", "--endpoint", endpoint, "--bucket", "b", "--prefix", "p"])
        #expect(added.status == 0, "\(added.text)")
        try await mac.whileServing {
            try await eventually { try await store.syncStatus().isEverythingSent }
        }
        return (mac, store, bucket)
    }

    private func addFilm(_ byte: UInt8, to store: LogStore) async throws {
        let film = try store.content(Data(repeating: byte, count: 5_000))
        try await store.write { try $0.setData(film, of: $0.createNode()) }
    }

    /// To lose what waits comes last. Once it is sent, the graph goes without another question. The
    /// question doesn't wait for the time that an upload gets, which is longer than this test may take.
    @Test(.timeLimit(.minutes(5)), arguments: [NameAnswer.other(0), .other(1), .name])
    func offersToSendLargeFilesFirst(answer: NameAnswer) async throws {
        let (mac, store, bucket) = try await onMobileData(patience: .seconds(3_600))
        let questions = Questions(other: answer) { _ in false }
        try await mac.whileServing {
            try await addFilm(7, to: store)
            if answer == .other(1) {
                let error = await #expect(throws: ServiceError.self) { try await remove(from: mac, questions) }
                #expect(error?.description == "g stays on this device. Its large files are sent once this device "
                    + "is on Wi-Fi. After that, g can be removed")
                #expect(try await !store.syncState().isRetired)
                #expect(try await store.sendingAnywhere() == nil)
                #expect(isThere(mac.path("g")))
            } else {
                let text = try await remove(from: mac, questions)
                #expect(text.contains("1 change is lost that only it had") == (answer == .name), "\(text)")
                #expect(!isThere(mac.path("g")))
            }
        }
        #expect(await bucket.files == (answer == .other(0) ? 1 : 0))
        #expect(questions.texts == ["""
            1 change is only on this device, and waits for Wi-Fi because of 1 large file (5 kB). A hotspot and Low \
            Data Mode count as mobile data. Nothing is lost if you send it now, or if you wait for Wi-Fi and remove \
            the graph after that. If you type the name instead, what is only here is lost for good.
            Send over mobile data, then remove
            Wait for Wi-Fi
            """])
    }

    /// Then it would be untrue that nothing is lost once the files are sent.
    @Test(.timeLimit(.minutes(5))) func offersNoSendingBesideDamage() async throws {
        let (mac, store, _) = try await onMobileData(patience: .seconds(3_600))
        try await store.write { _ = try $0.createNode() }
        try await addFilm(7, to: store)
        try await store.loseTheLastButOne()
        let questions = Questions { _ in false }
        try await mac.whileServing {
            _ = await #expect(throws: ServiceError.declined) { try await remove(from: mac, questions) }
        }
        let question = try #require(questions.texts.first)
        #expect(question.contains("(log-incomplete). The reason: Files above 20 MB wait for Wi-Fi"), "\(question)")
        #expect(!question.contains("Nothing is lost") && !question.contains("Send over mobile data now"))
    }

    /// Wi-Fi wouldn't help a file that the bucket refuses for its size.
    @Test(.timeLimit(.minutes(5))) func saysThatTheBucketRefusesAFile() async throws {
        let (mac, store, bucket) = try await onMobileData(patience: .milliseconds(10))
        bucket.answer.withLock { $0 = .refuses }
        // The removal looks only for as long as its patience lasts. So the engine has done its part before
        // each look: first it says that the film waits, and then the bucket has refused it.
        let questions = Questions(other: .other(0)) { asked in
            if asked > 0 { return false }
            do {
                try await store.sendAnywhere()
                try await eventually(within: .seconds(3_600)) {
                    let isRefused = try await store.notices().contains { $0.contains("It is too large") }
                    let isHeld = try await store.activity().held != nil
                    let isAllowed = try await store.sendingAnywhere() != nil
                    return isRefused && !isHeld && !isAllowed
                }
            } catch {
                Issue.record(error)
            }
            return false
        }
        try await mac.whileServing {
            try await addFilm(7, to: store)
            try await eventually(within: .seconds(3_600)) { try await store.activity().held != nil }
            let error = await #expect(throws: ServiceError.self) { try await remove(from: mac, questions) }
            #expect(error?.description == "g stays on this device. Nothing was sent completely by then. "
                + "Large files are sent only over Wi-Fi again")
            let state = try await GraphSyncState(of: store, nil)
            #expect(state.activity.held == nil)
            #expect(try await store.notices().contains { $0.contains("It is too large") })
        }
        #expect(questions.texts.count == 2)
        let question = try #require(questions.texts.last)
        #expect(question.hasPrefix("1 change is only on this device. The reason: "), "\(question)")
        #expect(question.contains("It is too large"), "\(question)")
        #expect(!question.contains("Wi-Fi") && !question.contains("Send over mobile data now"), "\(question)")
    }

    /// The user agreed to it for the removal only. What is under way is cut short too.
    @Test(.timeLimit(.minutes(5))) func aStopEndsTheSending() async throws {
        let (mac, store, bucket) = try await onMobileData(patience: .seconds(3_600))
        bucket.answer.withLock { $0 = .stalls }
        try await mac.whileServing {
            try await addFilm(7, to: store)
            let removal = Task { try await remove(from: mac, Questions(other: .other(0))) }
            try await eventually { bucket.begun.withLock { $0 } > 0 }
            removal.cancel()
            let error = await #expect(throws: ServiceError.self) { try await removal.value }
            #expect(error?.description == "Interrupted. g stays on this device. Nothing was sent completely by "
                + "then. Large files are sent only over Wi-Fi again (interrupted)")
            #expect(try await store.sendingAnywhere() == nil)
            try await eventually { bucket.cut.withLock { $0 } == 1 }
            bucket.answer.withLock { $0 = .takes }
            // Whatever else is to be sent goes.
            try await store.write { _ = try $0.createNode() }
            try await eventually { try await store.unsentChanges().count == 1 }
        }
        #expect(await bucket.files == 0)
    }

    /// Each number is said once. A file was missing when its change was sent, so no change waits for it.
    @Test(.timeLimit(.minutes(5))) func saysOnceWhatWaits() async throws {
        let (mac, store, _) = try await onMobileData(patience: .seconds(3_600))
        let content = try store.content(Data(repeating: 1, count: 5_000))
        let (file, away) = (store.blobs.url(for: content.hash!), mac.root.appending(path: "away"))
        try FileManager.default.moveItem(at: file, to: away)
        try await store.write { try $0.setData(content, of: $0.createNode()) }
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        try FileManager.default.moveItem(at: away, to: file)

        let questions = Questions { _ in false }
        try await mac.whileServing {
            for byte in UInt8(2)...3 {
                _ = await #expect(throws: ServiceError.declined) { try await remove(from: mac, questions) }
                try await addFilm(byte, to: store)
            }
            _ = await #expect(throws: ServiceError.declined) { try await remove(from: mac, questions) }
        }
        let rest = ". A hotspot and Low Data Mode count as mobile data. Nothing is lost if you send "
        let begins = [
            "1 large file (5 kB) is only on this device, and waits for Wi-Fi\(rest)it now",
            "1 change and 1 file are only on this device, and wait for Wi-Fi because of 2 large files (10 kB)"
                + "\(rest)them now",
            "2 changes and 1 file are only on this device, and wait for Wi-Fi because of 3 large files (15 kB)"
                + "\(rest)them now",
        ]
        #expect(questions.texts.count == begins.count)
        for (text, begin) in zip(questions.texts, begins) { #expect(text.hasPrefix(begin), "\(text)") }
    }

    /// The damage is what the user is told of, also if the permission to send can't be taken back.
    @Test(.timeLimit(.minutes(5)), arguments: [false, true])
    func damageEndsTheSending(staysAllowed: Bool) async throws {
        let (mac, store, bucket) = try await onMobileData(patience: .seconds(3_600))
        bucket.answer.withLock { $0 = .stalls }
        try await mac.whileServing {
            try await addFilm(7, to: store)
            let removal = Task { try await remove(from: mac, Questions(other: .other(0))) }
            try await eventually { bucket.begun.withLock { $0 } > 0 }
            if staysAllowed { try await store.keepThePermission() }
            try await store.loseItsLog()
            let error = await #expect(throws: (any Error).self) { try await removal.value }
            let text = describe(try #require(error))
            #expect(text.hasPrefix("g wasn't removed. Its database can't be read, so nobody can tell what is only on "
                + "this device: "), "\(text)")
            #expect(text.contains("no such table: change"), "\(text)")
            let repair = "`ge sync rebuild \(mac.path("g"))` repairs it or says what helps. After that it can be removed"
            #expect(text.contains(repair), "\(text)")
            #expect(text.hasSuffix(staysAllowed
                ? "\(repair). Large files may still be sent over mobile data, since that couldn't be taken back: "
                    + "the graph's database failed (sqlite-error 1811: it stays)" : repair), "\(text)")
            #expect(try await (store.sendingAnywhere() != nil) == staysAllowed)
        }
        #expect(LogStore.isGraph(store.directory))
    }

    /// The name was typed for the first film only, and this device can still send the second.
    @Test(.timeLimit(.minutes(5))) func asksAgainBeforeItRetires() async throws {
        let (mac, store, _) = try await onMobileData(patience: .seconds(3_600))
        let wasRetired = Mutex<[Bool]>([]), texts = Mutex<[String]>([])
        var context = mac.context
        context.confirmByName = { text, _, others in
            texts.withLock { $0.append(text) }
            let isRetired = (try? await store.syncState().isRetired) ?? true
            let isFirst = wasRetired.withLock { $0.append(isRetired); return $0.count == 1 }
            #expect(others.count == 2)
            if isFirst { try? await addFilm(8, to: store) }
            return isFirst ? .name : nil
        }
        let actions = GraphActions(try mac.store("g"), context)
        try await mac.whileServing {
            try await addFilm(7, to: store)
            _ = await #expect(throws: ServiceError.declined) { try await actions.remove() }
        }
        #expect(wasRetired.withLock { $0 } == [false, false])
        #expect(texts.withLock { $0.last }?.hasPrefix("2 changes are only on this device, and wait for Wi-Fi because of "
            + "2 large files (10 kB). ") == true)
        #expect(try await !store.syncState().isRetired)
    }

    /// It was missing when its change was sent, so no change waits for it.
    @Test func asksBeforeItLosesAFile() async throws {
        let (mac, store) = try await synced(patience: .seconds(1))
        let content = try store.content(Data(repeating: 1, count: 5_000))
        try await store.write { try $0.setData(content, of: $0.createNode()) }
        let (file, away) = (store.blobs.url(for: content.hash!), mac.root.appending(path: "away"))
        try FileManager.default.moveItem(at: file, to: away)
        try await mac.whileServing {
            try await eventually { try await !store.missingFiles().isEmpty }
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        try FileManager.default.moveItem(at: away, to: file)
        #expect(try await !store.syncStatus().isEverythingSent)

        let declining = Questions { _ in false }
        await #expect(throws: ServiceError.declined) { try await remove(from: mac, declining) }
        let question = try #require(declining.texts.first)
        #expect(question.hasPrefix("1 file is only on this device. The reason: "), "\(question)")
        #expect(isThere(file.path))
        #expect(try await remove(from: mac).contains("1 file is lost that only it had. "))
        #expect(!isThere(mac.path("g")))
    }

    /// Nobody has given up what was added while the question waited.
    @Test func asksAgainIfMoreIsOnlyHere() async throws {
        let (mac, store) = try await synced(patience: .seconds(1))
        try await store.write { _ = try $0.createNode() }
        let questions = Questions { [store] asked in
            if asked == 0 { _ = try? await store.write { try $0.createNode() } }
            return true
        }
        _ = try await remove(from: mac, questions)
        #expect(questions.texts.map { $0.prefix(12) } == ["1 change is ", "2 changes ar"])
        #expect(!isThere(mac.path("g")))
    }

    /// An earlier retirement says nothing of what the bucket has now.
    @Test func doubtsAnEarlierRetirement() async throws {
        let (mac, store) = try await synced()
        let retired = try await mac.whileServing { try await mac.run(["retire", "g"]) }
        #expect(retired.status == 0)
        let questions = Questions { _ in false }
        await #expect(throws: ServiceError.declined) { try await remove(from: mac, questions) }
        let question = try #require(questions.texts.first)
        #expect(question.hasPrefix("As far as this device knows, everything was sent, but nothing has confirmed"))
        #expect(question.contains("retired before") && question.contains("`ge sync rejoin \(mac.path("g"))`"))
        #expect(try await store.maintenance() == nil)
    }

    enum Obstacle: CaseIterable { case declined, cancelled, otherProgram, noPermission }

    /// An edit comes when the engine sends nothing more, so the user is asked once the device is retired.
    /// They can't know that it is if the graph then stays.
    @Test(arguments: Obstacle.allCases) func saysThatARetiredGraphStays(_ obstacle: Obstacle) async throws {
        let (mac, store) = try await synced(lockPatience: obstacle == .otherProgram ? .milliseconds(10) : nil)
        defer { chmod(mac.root.path, 0o755) }
        let isEdited = Mutex(false), lock = Mutex<EngineLock?>(nil)
        let questions = Questions { _ in
            switch obstacle {
            case .declined: return false
            case .noPermission: chmod(mac.root.path, 0o555)
            case .cancelled, .otherProgram:
                do {
                    try mac.configuration.change { $0.graphs = [] }
                    let taken = try await EngineLock.acquire(graph: store.directory)
                    lock.withLock { $0 = taken }
                } catch {
                    Issue.record(error)
                }
            }
            return true
        }
        try await mac.whileServing {
            try await eventually { try EngineLock.isHeld(graph: store.directory) }
            let error = await #expect(throws: (any Error).self) {
                _ = try await remove(from: mac, questions) { progress in
                    if obstacle == .cancelled, progress.hasPrefix("Waiting until no other program") {
                        withUnsafeCurrentTask { $0?.cancel() }
                    }
                    guard progress.hasPrefix("Waiting for the sync service"),
                        !isEdited.withLock({ let old = $0; $0 = true; return old })
                    else { return }
                    let isWritten = DispatchSemaphore(value: 0)
                    Task.detached {
                        _ = try? await store.write { try $0.createNode() }
                        isWritten.signal()
                    }
                    isWritten.wait()
                }
            }
            let stays = "g stays on this device, which doesn't sync it any more, since it is retired. "
                + "`ge sync rejoin \(mac.path("g"))` lets it sync again"
            let expected = switch obstacle {
            case .declined, .cancelled: "Interrupted. \(stays) (interrupted)"
            case .otherProgram:
                "\(stays). It wasn't deleted, since another program still syncs or changes it. Try again later "
                    + "(sync-service-busy)"
            case .noPermission:
                "\(stays). It wasn't deleted: "
                    + describe(GraphStoreError.fileSystem(path: mac.path("g"), errno: EACCES))
            }
            #expect(describe(try #require(error)) == expected)
        }
        #expect(questions.texts == ["1 change is only on this device. If you go on, what is only here is lost for good."])
        #expect(try await store.syncState().isRetired)
        #expect(try await store.maintenance() == nil)
        #expect(try mac.configuration.load().graphs.allSatisfy { $0.recoveries.isEmpty })
    }

    /// Of as many changes as the user agreed to, one can be another.
    @Test func comparesWhichChangesAreOnlyHere() async throws {
        let store = try await Mac().create("g")
        while try await store.onlyHere().unsent < 5 { try await store.write { _ = try $0.createNode() } }
        func only(_ unsent: String) async throws -> OnlyHere {
            try await store.markUnsent(unsent)
            return try await store.onlyHere()
        }
        let (all, some, others) = (try await only("1"), try await only("n IN (1, 3, 4)"), try await only("n IN (2, 3, 4)"))
        #expect((all.unsent, some.unsent, others.unsent) == (5, 3, 3))
        #expect(some.isWithin(all) && others.isWithin(all) && some.isWithin(some))
        #expect(!others.isWithin(some) && !some.isWithin(others) && !all.isWithin(some))
    }

    /// They were sent once, and a listing shows that they are gone.
    @Test func countsWhatTheBucketHasLost() async throws {
        let (mac, _) = try await synced()
        let segments = FileManager.default.enumerator(at: mac.bucketURL, includingPropertiesForKeys: nil)!
            .compactMap { $0 as? URL }.filter { $0.lastPathComponent.removingPercentEncoding!.contains("/ops/v1/") }
        #expect(!segments.isEmpty)
        for segment in segments { try FileManager.default.removeItem(at: segment) }
        let questions = Questions { _ in false }
        try await mac.whileServing {
            _ = await #expect(throws: ServiceError.declined) { try await remove(from: mac, questions) }
        }
        let question = try #require(questions.texts.first)
        #expect(question.hasPrefix("The bucket lacks 1 change that this device holds, maybe as the only one. "))
        #expect(question.contains("The reason: A repair of the bucket sends what it lacks"), "\(question)")
    }

    // MARK: Refusing

    @Test func refusesWhileSomethingElseWaits() async throws {
        let (mac, store) = try await synced()
        func refusal(_ change: (inout ConfiguredGraph) -> Void) async throws -> String {
            let old = try mac.configuration.load().graphs
            defer { try? mac.configuration.change { $0.graphs = old } }
            var graph = old[0].graph
            change(&graph)
            let entry = GraphConfiguration(directory: mac.path("g"), graph)
            try mac.configuration.change { $0.graphs = [entry] }
            let questions = Questions()
            do {
                _ = try await remove(from: mac, questions)
                return "removed"
            } catch {
                #expect(questions.texts.isEmpty)
                return describe(error)
            }
        }
        let state = try await store.syncState()
        #expect(try await refusal { $0.pausedSince = .now }.contains("(graph-paused)"))
        #expect(try await refusal { $0.recoveries = [.init(.rebuild)] }.contains("(recovery-unfinished)"))
        #expect(try await refusal {
            $0.origin = GraphOrigin(.move, from: state.place, to: state.place, device: state.device)
        }.contains("(move-pending)"))
        try await store.set(.rebuilding)
        #expect(try await refusal { _ in }.contains("(graph-in-maintenance: rebuilding)"))
        #expect(isThere(mac.path("g")))
    }

    /// The app names the button for it.
    @Test(arguments: [false, true]) func refusesWhatCantBeRead(isSynced: Bool) async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        if isSynced { #expect(try await mac.run(["add", "g"] + mac.remote).status == 0) }
        try await store.loseItsLog()
        let questions = Questions()
        let error = await #expect(throws: (any Error).self) { try await remove(from: mac, questions) }
        let text = describe(try #require(error))
        #expect(text.hasPrefix("g wasn't removed. Its database can't be read, so nobody can tell what is only on "
            + "this device: "), "\(text)")
        #expect(text.contains("(sqlite-error 1: "), "\(text)")
        #expect(text.hasSuffix(". `ge sync rebuild \(mac.path("g"))` repairs it or says what helps. After that it "
            + "can be removed") == isSynced, "\(text)")
        #expect(questions.texts.isEmpty)
        #expect(LogStore.isGraph(store.directory))
    }

    // MARK: The Trash

    /// A stand-in, which gives the folder another name.
    private func trash(_ mac: Mac, before: @escaping @Sendable (URL) throws -> Void = { _ in }) -> Trash {
        Trash(check: { _ in }, move: { [place = mac.path("trash/g 2")] folder in
            try before(folder)
            try FileManager.default.createDirectory(
                atPath: mac.path("trash"), withIntermediateDirectories: true)
            try FileManager.default.moveItem(atPath: folder.path, toPath: place)
            return URL(filePath: place)
        })
    }

    /// The whole folder goes there, as an ordinary retired graph, which can rejoin if the user puts it back.
    @Test func movesASyncedGraphToTheTrash() async throws {
        let (mac, store) = try await synced()
        let open = try mac.store("g"), questions = Questions()
        try Data().write(to: store.directory.appending(path: "notes.txt"))
        let isLocked = Mutex(false)
        let text = try await mac.whileServing {
            try await remove(from: mac, questions, trash: trash(mac) { folder in
                let other = try LogStore.openDatabase(in: folder, create: false)
                let isFree = try other.beginIfFree()
                isLocked.withLock { $0 = !isFree }
            })
        }
        #expect(questions.texts.isEmpty)
        #expect(text == "g is removed from this device. Its folder is in the Trash now: \(mac.path("trash/g 2")). "
            + "The bucket keeps the graph, and its key and the bucket's credentials stay, so you can join it again")
        #expect(isLocked.withLock { $0 })
        #expect(try mac.configuration.load().graphs.isEmpty)
        #expect(isThere(mac.path("trash/g 2/notes.txt")))

        // Whoever still has it open writes nothing, there or where it was.
        let error = await #expect(throws: (any Error).self) { try await open.write { _ = try $0.createNode() } }
        #expect(describe(try #require(error)).contains("(graph-moved)"))
        #expect(!isThere(mac.path("g")))

        try FileManager.default.moveItem(atPath: mac.path("trash/g 2"), toPath: mac.path("g"))
        let back = try mac.store("g")
        #expect(try await back.maintenance() == nil)
        #expect(try await back.syncState().isRetired)
        try await back.write { _ = try $0.createNode() }
        let status = try await mac.run(["status", "g"]).text
        #expect(status.contains("after `ge sync add \(mac.path("g"))`, `ge sync rejoin \(mac.path("g"))` makes it"),
            "\(status)")
        #expect(try await mac.run(["add", "g"]).status == 0)
        try await mac.whileServing {
            #expect(try await mac.run(["rejoin", "g"]).status == 0)
            try await eventually { try await back.syncStatus().isEverythingSent }
        }
    }

    /// Before anything is asked or done.
    @Test func refusesADiskWithoutATrash() async throws {
        let (mac, store) = try await synced()
        try await store.write { _ = try $0.createNode() }
        let questions = Questions()
        let none = Trash(
            check: { _ in throw CocoaError(.featureUnsupported) },
            move: { _ in
                Issue.record("it was moved")
                return nil
            })
        let error = await #expect(throws: (any Error).self) { try await remove(from: mac, questions, trash: none) }
        let text = describe(try #require(error))
        #expect(text.hasPrefix("g wasn't removed, since its disk has no Trash that it can go to: "), "\(text)")
        #expect(text.contains("NSCocoaErrorDomain 3328") && text.hasSuffix(". Nothing was changed"), "\(text)")
        #expect(questions.texts.isEmpty)
        #expect(try await !store.syncState().isRetired)
        #expect(LogStore.isGraph(store.directory))
    }

    /// As if the user doesn't let the app do it when macOS asks.
    @Test(arguments: [false, true]) func staysIfMacOSRefusesTheMove(isSynced: Bool) async throws {
        let mac = isSynced ? try await synced().0 : Mac()
        if !isSynced { _ = try await mac.create("g") }
        let refusing = trash(mac) { _ in throw CocoaError(.fileWriteNoPermission) }
        let error = try await mac.whileServing {
            await #expect(throws: (any Error).self) { try await remove(from: mac, trash: refusing) }
        }
        let text = describe(try #require(error))
        #expect(text.hasPrefix(isSynced
            ? "g stays on this device, which doesn't sync it any more, since it is retired. `ge sync rejoin "
                + "\(mac.path("g"))` lets it sync again. It wasn't moved to the Trash: "
            : "g wasn't moved to the Trash: "), "\(text)")
        #expect(text.contains("NSCocoaErrorDomain 513"), "\(text)")
        #expect(try mac.configuration.load().graphs.allSatisfy { $0.recoveries.isEmpty })
        try await mac.store("g").write { _ = try $0.createNode() }
    }

    @Test func staysIfMacOSOnlySaysThatItHasMovedIt() async throws {
        let (mac, _) = try await synced()
        let error = try await mac.whileServing {
            await #expect(throws: (any Error).self) {
                try await remove(from: mac, trash: Trash(check: { _ in }, move: { $0 }))
            }
        }
        #expect(describe(try #require(error)).hasSuffix("lets it sync again. It wasn't moved to the Trash: "
            + "macOS reported no error, but the folder is still at \(mac.path("g"))"))
        #expect(try mac.configuration.load().graphs[0].recoveries.isEmpty)
        try await mac.store("g").write { _ = try $0.createNode() }
    }

    /// On a disk of its own, in what macOS takes for its Trash.
    @Test func knowsTheTrashOfAnotherDisk() throws {
        let root = Mac().root
        let (disk, image) = (root.appending(path: "disk"), root.appending(path: "image").path)
        func hdiutil(_ arguments: String...) throws {
            let process = Process()
            process.executableURL = URL(filePath: "/usr/bin/hdiutil")
            process.arguments = arguments
            (process.standardOutput, process.standardError) = (FileHandle.nullDevice, FileHandle.nullDevice)
            try process.run()
            process.waitUntilExit()
            try #require(process.terminationStatus == 0, "hdiutil \(arguments)")
        }
        try FileManager.default.createDirectory(at: disk, withIntermediateDirectories: true)
        try hdiutil("create", "-size", "20m", "-type", "SPARSE", "-fs", "APFS", "-volname", "trash", image)
        try hdiutil("attach", "-nobrowse", "-mountpoint", disk.path, "\(image).sparseimage")
        defer { try? hdiutil("detach", "-force", disk.path) }
        let folders = ["g", ".Trashes/\(getuid())/g"].map { disk.appending(path: $0) }
        for folder in folders {
            try FileManager.default.createDirectory(at: folder, withIntermediateDirectories: true)
        }
        #expect(folders.map(Trash.contains) == [false, true])
    }

    @Test func asksBeforeALocalGraphGoesToTheTrash() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        let questions = Questions()
        #expect(try await remove(from: mac, questions, trash: trash(mac))
            == "g is removed from this device. Its folder is in the Trash now: \(mac.path("trash/g 2"))")
        #expect(questions.texts == ["g isn't synced, so this may be the only copy of it. If you go on, its folder "
            + "goes to the Trash. Once that is emptied, it is gone for good."])
    }

    /// The question is asked again then.
    @Test func movesNothingIfMoreIsOnlyHere() async throws {
        let (mac, store) = try await synced()
        let agreed = try await store.onlyHere()
        try await store.write { _ = try $0.createNode() }
        #expect(try await store.moveAway(givingUp: agreed, trash(mac).move) == nil)
        #expect(LogStore.isGraph(store.directory))
        let moved = try await store.moveAway(givingUp: store.onlyHere(), trash(mac).move)
        #expect(moved?.here.unsent == 1)
        #expect(isThere(mac.path("trash/g 2")))
    }

    /// What is left is ended by the commands that `ge sync status` names, or in the app.
    @Test(arguments: [false, true]) func canBeStoppedAroundTheMove(isMoved: Bool) async throws {
        let (mac, store) = try await synced()
        _ = try await mac.whileServing { try await mac.run(["retire", "g"]) }
        try markEntry(mac)
        if isMoved { _ = try await store.moveAway(givingUp: store.onlyHere(), trash(mac).move) }
        let command = isMoved ? "forget" : "resume"
        let status = try await mac.run(["status", "g"]).text
        #expect(status.contains("`ge sync \(command) \(mac.path("g"))`"), "\(status)")
        #expect(status.contains("It may be in the Trash") == isMoved && !(isMoved && status.contains("resume")))
        #expect(try await mac.run([command, "g"]).status == 0)
        #expect(try mac.configuration.load().graphs.allSatisfy { $0.recoveries.isEmpty && !isMoved })
        if !isMoved { _ = try await remove(from: mac, trash: trash(mac)) }
        #expect(isThere(mac.path("trash/g 2")) && !isThere(mac.path("g")))
    }

    /// Not the link, which would leave the graph where it is.
    @Test func movesTheFolderThatALinkLeadsTo() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        try FileManager.default.moveItem(atPath: mac.path("g"), toPath: mac.path("real"))
        try FileManager.default.createSymbolicLink(atPath: mac.path("g"), withDestinationPath: mac.path("real"))
        let store = try LogStore(at: mac.root.appending(path: "g", directoryHint: .isDirectory), options: .test)
        _ = try await store.moveAway(givingUp: store.onlyHere(), trash(mac).move)
        let moved = mac.path("trash/g 2")
        #expect(LogStore.isGraph(URL(filePath: moved)) && !isThere("\(mac.root.path)/real"))
    }

    // MARK: Interruptions

    /// The app ends before the folder is hidden.
    @Test(arguments: [false, true]) func takesBackWhatHasOnlyBegun(isJoining: Bool) async throws {
        let (mac, store) = try await synced()
        if isJoining { try await store.set(.joining) }
        try markEntry(mac)
        let here = try await store.onlyHere()
        #expect(try await store.beginRemoval(givingUp: here) == here)
        if !isJoining {
            #expect(throws: GraphStoreError.inMaintenance(.removing)) { try mac.store("g") }
        }
        let (takenBack, problems) = await startAgain(mac)
        #expect(takenBack.map { realPath($0.path) } == (isJoining ? [] : [mac.path("g")]))
        #expect(problems.isEmpty)
        #expect(try mac.configuration.load().graphs[0].recoveries.isEmpty)
        #expect(try await mac.store("g").maintenance() == (isJoining ? .joining : nil))
    }

    /// The app ends after each step once the folder is hidden.
    @Test(arguments: 0...4, [false, true])
    func finishesWhatCantBeTakenBack(steps: Int, isJoining: Bool) async throws {
        let (mac, store) = try await synced()
        try await addFile("a", to: store)
        if isJoining { try await store.set(.joining) }
        try markEntry(mac)
        _ = try await store.beginRemoval(givingUp: store.onlyHere())
        let hidden = try await store.hide().directory
        if steps >= 1 { try FileManager.default.removeItem(at: hidden.appending(path: "blobs")) }
        if steps >= 2 {
            do {
                let db = try LogStore.openDatabase(in: hidden, create: false)
                #expect(try db.row("PRAGMA wal_checkpoint(TRUNCATE)")!.int(0) == 0)
            }
            for name in ["sync.lock", "long-write.lock", "waiting-edit.lock", "graph.sqlite3-wal", "graph.sqlite3-shm"] {
                unlink(hidden.appending(path: name).path)
            }
        }
        if steps >= 3 { unlink(hidden.appending(path: "graph.sqlite3").path) }
        if steps >= 4 { #expect(rmdir(hidden.path) == 0) }
        #expect(await startAgain(mac).problems.isEmpty)
        #expect(!isThere(hidden.path) && !isThere(mac.path("g")))
        #expect(try mac.configuration.load().graphs.isEmpty)
    }

    /// As on a full disk, where the space comes only from deleting the graph.
    @Test func deletesTheGraphAlthoughItsEntryStays() async throws {
        let (mac, store) = try await synced()
        try markEntry(mac)
        _ = try await store.beginRemoval(givingUp: store.onlyHere())
        _ = try await store.hide()
        let support = mac.configuration.url.deletingLastPathComponent().path
        defer { chmod(support, 0o755) }
        chmod(support, 0o555)
        let problems = await startAgain(mac).problems
        #expect(problems.count == 1)
        #expect(problems.first?.hasPrefix("The sync settings of a graph that is removed from this device aren't "
            + "deleted yet: ") == true, "\(problems)")
        #expect(try hidden(mac).isEmpty)
        #expect(try mac.configuration.load().graphs.count == 1)
        chmod(support, 0o755)
        #expect(await startAgain(mac).problems.isEmpty)
        #expect(try mac.configuration.load().graphs.isEmpty)
    }

    /// Nothing else would end its mark.
    @Test func removesAnEntryThatNamesAnotherGraph() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        let entry = GraphConfiguration(
            directory: mac.path("g"),
            ConfiguredGraph(testGraph, remote: RemoteOptions(endpoint: mac.place.endpoint, bucket: "b", prefix: "p")))
        try mac.configuration.change { $0.graphs = [entry] }
        #expect(try await remove(from: mac) == "g is removed from this device")
        #expect(try mac.configuration.load().graphs.isEmpty)
    }

    /// Whatever isn't surely a graph that is being deleted stays, and the user hears of it.
    @Test func keepsWhatMayBeSomethingElse() async throws {
        let mac = Mac(), manager = FileManager.default
        let id = try await mac.create("g").graphID().hex
        func name(_ graph: String, _ random: String = "0123456789abcdef") -> String { ".removed-\(graph)-\(random)" }
        func copy(to name: String, _ maintenance: Maintenance? = .removing) async throws -> URL {
            let copy = URL(filePath: mac.path(name), directoryHint: .isDirectory)
            try manager.copyItem(atPath: mac.path("g"), toPath: copy.path)
            if let maintenance { try await LogStore(at: copy, options: .test).set(maintenance) }
            return copy
        }

        for (graph, maintenance) in [
            (id, nil), (id, .rebuilding), (testGraph.hex, .removing), (testGraph.hex, .joining),
        ] as [(String, Maintenance?)] {
            let other = try await copy(to: name(graph), maintenance)
            #expect(await startAgain(mac).problems.map { $0.contains("(graph-not-removed)") } == [true])
            #expect(LogStore.isGraph(other))
            try manager.removeItem(at: other)
        }

        // No database says what this was.
        let lost = URL(filePath: mac.path(name(id)), directoryHint: .isDirectory)
        try manager.createDirectory(at: lost.appending(path: "blobs"), withIntermediateDirectories: true)
        #expect(await startAgain(mac).problems.map { $0.contains("(graph-not-removed)") } == [true])
        #expect(isThere(lost.appending(path: "blobs").path))
        try manager.removeItem(at: lost.appending(path: "blobs"))
        #expect(await startAgain(mac).problems.isEmpty)
        #expect(!isThere(lost.path))

        // Names that only look alike, and a marked graph with an ordinary name, such as a restored one.
        for name in [name(id, "0123"), name(id, "0123456789ABCDEF"), name("xyz"), ".removed-"] {
            _ = try await copy(to: name)
        }
        _ = try await copy(to: "restored")
        #expect(await startAgain(mac).takenBack.map(\.lastPathComponent) == ["restored"])
        #expect(try hidden(mac).count == 4)
        _ = try mac.store("restored")
    }

    // MARK: Files

    /// The folder is the graph's. What a link in it leads to isn't.
    @Test func deletesAllThatIsInTheFolder() async throws {
        let mac = Mac(), manager = FileManager.default
        let store = try await mac.create("g")
        let outside = mac.root.appending(path: "outside")
        try await addFile("a", to: store)
        try manager.createDirectory(at: outside, withIntermediateDirectories: true)
        try Data("mine".utf8).write(to: outside.appending(path: "file"))
        for name in [".DS_Store", "notes.txt", "folder/notes.txt", "blobs/ab/notes.txt"] {
            let file = store.directory.appending(path: name)
            try manager.createDirectory(at: file.deletingLastPathComponent(), withIntermediateDirectories: true)
            try Data().write(to: file)
        }
        for name in ["link", "blobs/cd"] {
            try manager.createSymbolicLink(at: store.directory.appending(path: name), withDestinationURL: outside)
        }
        #expect(try await remove(from: mac) == "g is removed from this device")
        #expect(try hidden(mac).isEmpty)
        #expect(try Data(contentsOf: outside.appending(path: "file")) == Data("mine".utf8))
    }

    @Test func followsNoLinkToAFolder() async throws {
        let (mac, manager) = (Mac(), FileManager.default)
        let store = try await mac.create("g")
        _ = try await store.beginRemoval(givingUp: store.onlyHere())
        let hidden = try await store.hide().directory
        let elsewhere = mac.root.appending(path: "elsewhere", directoryHint: .isDirectory)
        try manager.moveItem(at: hidden, to: elsewhere)
        try manager.createSymbolicLink(
            at: mac.root.appending(path: hidden.lastPathComponent), withDestinationURL: elsewhere)
        #expect(await startAgain(mac).problems.count == 1)
        #expect(LogStore.isGraph(elsewhere))
    }

    /// A file that no change names isn't counted, here or by the sync service, and goes with the graph.
    @Test func deletesFilesThatNothingNames() async throws {
        let (mac, store) = try await synced()
        _ = try store.content(Data(repeating: 1, count: 5_000))
        #expect(FileManager.default.enumerator(atPath: store.blobs.root.path)!.contains { "\($0)".count > 64 })
        #expect(try await store.onlyHere().isNothing)
        #expect(try await store.syncStatus().isEverythingSent)
        let questions = Questions()
        _ = try await mac.whileServing { try await remove(from: mac, questions) }
        #expect(questions.texts.isEmpty)
        #expect(!isThere(mac.path("g")))
        #expect(try hidden(mac).isEmpty)
    }

    /// Another window can have the graph open, and a new graph can take its name.
    @Test func anOpenGraphWritesNothingMore() async throws {
        let mac = Mac()
        let window = try await mac.create("g")
        _ = try await remove(from: mac)
        func writes() async -> [Bool] {
            [
                (try? await window.write { try $0.createNode() }) != nil,
                (try? window.content(Data(repeating: 1, count: 5_000))) != nil,
            ]
        }
        #expect(await writes() == [false, false])
        #expect(throws: (any Error).self) { try EngineLock.isHeld(graph: window.directory) }
        #expect(!isThere(mac.path("g")))

        let new = try await mac.create("g")
        let newest = try await new.syncState().newestChange
        #expect(await writes()[0] == false)
        #expect(try await new.syncState().newestChange == newest)
    }
}

extension LogStore {
    fileprivate func set(_ maintenance: Maintenance) async throws {
        try await transaction(by: .engine) { try tables.setMaintenance(maintenance) }
    }

    fileprivate func markUnsent(_ condition: String) async throws {
        try await transaction(by: .engine) { try db.run("UPDATE change SET not_sent = \(condition)") }
    }

    fileprivate func keepThePermission() async throws {
        try await transaction(by: .engine) {
            try db.execute("""
                CREATE TRIGGER stays BEFORE DELETE ON meta WHEN old.key = 'send_anywhere'
                BEGIN SELECT RAISE(ABORT, 'it stays'); END
                """)
        }
    }

    fileprivate func loseItsLog() async throws {
        try await transaction(by: .engine) { try db.execute("ALTER TABLE change RENAME TO gone") }
    }
}
