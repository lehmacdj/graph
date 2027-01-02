import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Which files the iPhone's own backup leaves out
/// (docs/storage-sync/rebuilding-and-recovery.md, Backups). What the system does with the mark
/// can't be tested here, only that the files have it.
@Suite(.removingGraphs) struct IPhoneBackupTests {
    let world: World

    init() { self.init(isOnIPhone: true) }

    init(isOnIPhone: Bool) {
        var world = World()
        world.setBackupMark = isOnIPhone ? Self.setBackupMark : nil
        self.world = world
    }

    /// The attribute that the system makes of `isExcludedFromBackup`, on both systems.
    static let backupMark = "com.apple.metadata:com_apple_backup_excludeItem"

    /// In the simulator, what an iPhone does. On a Mac the same without Foundation: a mark that it
    /// has set there can come back by itself after it was removed.
    static let setBackupMark = ContentStore.backupMarkOfIPhone ?? { file, isLeftOut in
        let value = Array("marked".utf8)
        let isDone = isLeftOut
            ? setxattr(file.path, backupMark, value, value.count, 0, 0) == 0
            : removexattr(file.path, backupMark, 0) == 0 || errno == ENOATTR
        if !isDone { throw GraphStoreError.fileSystem(path: file.path, errno: errno) }
    }

    // MARK: Helpers

    func isLeftOut(_ file: URL) throws -> Bool {
        if getxattr(file.path, Self.backupMark, nil, 0, 0, 0) >= 0 { return true }
        guard errno == ENOATTR else {
            throw GraphStoreError.fileSystem(path: file.path, errno: errno)
        }
        return false
    }

    func isLeftOut(_ hash: ContentHash, of machine: Machine) throws -> Bool {
        try isLeftOut(machine.store.blobs.url(for: hash))
    }

    /// The files here that the backup lacks.
    func leftOut(_ machine: Machine) async throws -> Set<ContentHash> {
        try await machine.heldFiles().filter { try isLeftOut($0, of: machine) }
    }

    func key(_ hash: ContentHash, _ graph: GraphID = testGraph) -> String {
        "\(graph.hex)/\(ObjectName.blob(testKeys(graph).blobTag(hash)).path)"
    }

    /// No file is left out that isn't where the database says that the graph is.
    func expectSafe(_ machine: Machine, _ location: SourceLocation = #_sourceLocation) async throws {
        let state = try await machine.store.syncState()
        for hash in try await leftOut(machine) {
            let remote = try #require(state.remote, sourceLocation: location)
            let object = await world.bucket(remote).bucket.object(key(hash, state.graph))
            #expect(object != nil, sourceLocation: location)
        }
    }

    func expectAllLeftOut(
        _ machine: Machine, count: Int, _ location: SourceLocation = #_sourceLocation
    ) async throws {
        try await expectSafe(machine, location)
        let files = try await leftOut(machine)
        #expect(files == (try await machine.heldFiles()), sourceLocation: location)
        #expect(files.count == count, sourceLocation: location)
    }

    func content(_ byte: UInt8) -> ContentHash { ContentHash(of: Data(repeating: byte, count: 3_000)) }

    func repair(_ machine: Machine) async throws {
        try await machine.store.requestRepair()
        try await world.settle([machine])
        #expect(try await machine.store.syncState().repair == nil)
    }

    /// The same graph where the program is stopped at each of its steps in turn, and goes on then.
    /// - Parameter begin: gives the graph as it is before the first step.
    func stopAtEachStep(
        files: Int, _ begin: (IPhoneBackupTests) async throws -> Machine
    ) async throws {
        var (step, isDone) = (0, false)
        while !isDone {
            let test = IPhoneBackupTests()
            let machine = try await begin(test)
            let (events, isOn) = test.world.stop(after: step)
            _ = try? await machine.cycle()
            _ = try? await machine.device()?.engine.serveWants()
            isOn.change { $0 = false }
            isDone = events.value <= step
            try await test.expectSafe(machine)
            let next = try await machine.restarted()
            try await test.expectSafe(next)
            try await test.world.settle([next])
            _ = try await next.device()?.engine.serveWants()
            try await test.expectAllLeftOut(next, count: files)
            step += World.stepsPerStop
        }
        #expect(step > World.stepsPerStop)
    }

    // MARK: The bucket gets a file, or is seen to have it

    /// It is in the backup until the bucket has it, and left out before the change that names it
    /// counts as sent.
    @Test func upload() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        try await expectAllLeftOut(machine, count: 2)
        try await machine.addFile(9)
        #expect(try !isLeftOut(content(9), of: machine))
        let puts = Shared(0)
        world.old.before { [key = key(content(9))] request, name in
            guard request == .put else { return }
            puts.change { $0 += 1 }
            let isLeftOut = try isLeftOut(content(9), of: machine)
            #expect(isLeftOut == (name != key))
        }
        try await machine.cycle()
        #expect(puts.value == 3)
        try await expectAllLeftOut(machine, count: 3)
    }

    @Test func uploadIsStopped() async throws {
        try await stopAtEachStep(files: 3) {
            let machine = try await $0.world.synced(testGraph, oldOptions)
            try await machine.addFile(9)
            return machine
        }
    }

    /// Two changes name one file, which another device has sent already.
    @Test func fileThatIsThereAlready() async throws {
        let a = try await world.synced(testGraph, oldOptions)
        let b = try await world.joined(testGraph, oldOptions)
        for _ in 0..<2 { try await b.addFile(1) }
        #expect(try !isLeftOut(content(1), of: b))
        world.old.before { request, key in
            #expect(request != .put || !key.contains("/blobs/"))
        }
        try await b.cycle()
        try await expectAllLeftOut(b, count: 1)
        try await expectAllLeftOut(a, count: 2)
    }

    /// The repair's listing has the file, and the change comes too late for its comparison. The
    /// repair still waits for another file, so the uploader goes by the listing too.
    @Test func addedDuringARepair() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        let key = key(content(101))
        try await world.old.bucket.delete(key)
        let isRefused = Shared(true)
        world.old.before { request, name in
            if request == .put, name == key, isRefused.value {
                throw InMemoryObjectStore.Fault(.put).error
            }
        }
        try await machine.store.requestRepair()
        _ = try await machine.cycle()
        try await machine.addFile(1)
        #expect(try await leftOut(machine) == [])
        _ = try await machine.cycle()
        #expect(try await machine.store.syncState().repair != nil)
        #expect(try await leftOut(machine) == [content(1)])
        isRefused.change { $0 = false }
        try await world.settle([machine])
        try await expectAllLeftOut(machine, count: 2)
    }

    /// Also while it arrives.
    @Test func download() async throws {
        let a = try await world.synced(testGraph, oldOptions)
        let large = try a.store.content(BlobTransfersTests.large)
        try await a.store.write { try $0.setData(large, of: try $0.createNode()) }
        try await a.cycle()
        let b = try await world.joined(testGraph, oldOptions)
        let parts = Shared(0)
        world.old.before { request, _ in
            let names = try? FileManager.default.contentsOfDirectory(atPath: b.store.blobs.root.path)
            for name in names ?? [] where name.hasPrefix(".tmp-") {
                parts.change { $0 += 1 }
                let isLeftOut = try isLeftOut(b.store.blobs.root.appending(path: name))
                #expect(isLeftOut)
            }
        }
        // One after the other, so that none is renamed while the hook looks at it.
        for hash in [content(1), large.hash!] {
            try await b.store.want(hash)
            _ = try await b.device()?.engine.serveWants()
        }
        #expect(parts.value > 0)
        try await expectAllLeftOut(b, count: 2)
    }

    @Test func downloadIsStopped() async throws {
        try await stopAtEachStep(files: 1) {
            _ = try await $0.world.synced(testGraph, oldOptions)
            let b = try await $0.world.joined(testGraph, oldOptions)
            try await b.store.want($0.content(1))
            return b
        }
    }

    /// Also what has arrived of a large one and stays for the next download. One that an older
    /// version left has no mark, and gets it when it goes on.
    @Test(arguments: [false, true]) func keptDownload(isFromBefore: Bool) async throws {
        let a = try await world.synced(testGraph, oldOptions)
        let hash = try a.store.content(BlobTransfersTests.large).hash!
        try await a.store.write {
            try $0.setData(
                .content(hash: hash, size: UInt64(BlobTransfersTests.large.count), inline: nil),
                of: try $0.createNode())
        }
        try await a.cycle()
        let b = try await world.joined(testGraph, oldOptions)
        let key = key(hash), gets = Shared(0)
        world.old.before { request, name in
            if request == .get, name == key, gets.change({ $0 += 1; return $0 }) > 2 {
                throw CancellationError()
            }
        }
        try await b.store.want(hash)
        _ = try? await b.device()?.engine.serveWants()
        let kept = try #require(b.store.blobs.downloads().first)
        #expect(kept.hash == hash)
        #expect(try isLeftOut(URL(filePath: kept.path)))

        if isFromBefore { try Self.setBackupMark(URL(filePath: kept.path), false) }
        world.old.before(nil)
        let next = try await b.restarted()
        try await next.cycle()
        _ = try await next.device()?.engine.serveWants()
        #expect(next.store.blobs.downloads().isEmpty)
        try await expectAllLeftOut(next, count: 1)
    }

    /// What had other content than its name says is emptied and renamed.
    @Test func keptDownloadBeginsAnew() throws {
        var blobs = ContentStore(root: temporaryGraphDirectory("blobs"))
        blobs.setBackupMark = Self.setBackupMark
        try FileManager.default.createDirectory(at: blobs.root, withIntermediateDirectories: true)
        let writer = try blobs.writer(for: content(1), isAnew: false)
        try writer.beginAnew()
        let kept = try #require(blobs.downloads().first)
        #expect(kept.path.hasSuffix("-anew"))
        #expect(try isLeftOut(URL(filePath: kept.path)))
    }

    // MARK: The bucket may lack a file

    /// A retired device doesn't look at the bucket any more, which the user may delete. After each
    /// commit, as a stop there would leave the directory, no file is left out if the database says
    /// that the device is retired.
    @Test func retires() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        _ = try await machine.store.requestOwnRetirement(
            of: machine.store.deviceID(), isForced: true)
        try await expectAllLeftOut(machine, count: 2)
        let copies = Shared<[URL]>([])
        world.commit.change {
            $0 = {
                let copy = try saved(machine)
                copies.change { $0.append(copy) }
            }
        }
        try await machine.cycle()
        world.commit.change { $0 = {} }
        #expect(try await machine.store.syncState().isRetired)
        #expect(try await leftOut(machine) == [])

        var retired = 0
        for copy in copies.value {
            let stopped = try Machine(world, copy, ConfiguredGraph(testGraph, remote: oldOptions))
            if try await stopped.store.syncState().isRetired {
                retired += 1
                #expect(try await leftOut(stopped) == [])
            }
            try await stopped.cycle()
            #expect(try await stopped.store.syncState().isRetired)
            #expect(try await leftOut(stopped) == [])
        }
        #expect(0 < retired && retired < copies.value.count)
    }

    /// Another device retires this one while it sends a file or fetches one. The request ends after
    /// the database says so, and before the engine stops what is under way.
    @Test(arguments: [InMemoryObjectStore.Request.put, .get])
    func retiredMeanwhile(request: InMemoryObjectStore.Request) async throws {
        let other = try await world.synced(testGraph, oldOptions)
        let phone = try await world.joined(testGraph, oldOptions)
        let engine = try #require(try await phone.device()).engine
        try await phone.store.want(content(101))
        _ = try await engine.serveWants()
        #expect(try isLeftOut(content(101), of: phone))
        try await world.settle([other])

        let file = request == .put ? content(9) : content(1), key = key(file)
        let isFirst = Shared(true), isRetired = Shared(false)
        world.commit.change {
            $0 = {
                if try isRetired.value || isLeftOut(content(101), of: phone) { return }
                isRetired.change { $0 = true }
                for _ in 0..<1_000 where !phone.store.blobs.contains(file) { usleep(2_000) }
            }
        }
        world.old.after { now, name in
            guard now == request, name == key, isFirst.change({ defer { $0 = false }; return $0 })
            else { return }
            try await other.store.requestRetirement(of: phone.store.deviceID())
            try await other.cycle()
            Task { await engine.cycle(.now) }
            for _ in 0..<1_000 where !isRetired.value {
                try? await Task.sleep(for: .milliseconds(2))
            }
        }
        if request == .put {
            try await phone.addFile(9)
            _ = try? await phone.cycle()
        } else {
            try await phone.store.want(file)
            _ = try? await engine.serveWants()
        }
        #expect(isRetired.value)
        // What `run` does after each cycle.
        _ = await engine.cycle(.now)
        _ = try await engine.serveWants()
        #expect(try await phone.store.syncState().isRetired)
        #expect(phone.store.blobs.contains(file))
        #expect(try await leftOut(phone) == [])
    }

    /// A person's look begins with a file although it isn't due, and with the next one if the bucket
    /// has that. Once the device is retired, none follows, whichever finds that first.
    @Test(arguments: [false, true]) func retiredDuringALook(isFoundByACycle: Bool) async throws {
        let other = try await world.synced(testGraph, oldOptions)
        let phone = try await world.joined(testGraph, oldOptions)
        let engine = try #require(try await phone.device()).engine
        world.old.before { request, key in
            if request == .put, key.contains("/blobs/") { throw InMemoryObjectStore.Fault(.put).error }
        }
        for byte in 9...12 { try await phone.addFile(UInt8(byte)) }
        _ = try await phone.cycle()
        world.old.before(nil)
        for byte in 9...12 { try await other.addFile(UInt8(byte)) }
        try await other.cycle()

        let heads = Shared(0)
        world.old.before { request, key in
            guard request == .head, key.contains("/blobs/") else { return }
            heads.change { $0 += 1 }
            // The answer is there when the engine stops this.
            for _ in 0..<1_000 where !Task.isCancelled {
                try? await Task.sleep(for: .milliseconds(2))
            }
        }
        try await phone.store.requestLook()
        _ = await engine.cycle(.due)
        for _ in 0..<1_000 where heads.value == 0 { try await Task.sleep(for: .milliseconds(2)) }
        #expect(heads.value == 1)
        let id = try await phone.store.deviceID()
        var record = try #require(try await phone.store.devices().first { $0.device == id })
        record.retired = .init(wall: world.clock.wall, by: testDevice(1))
        try await phone.store.record(record)
        if isFoundByACycle { #expect(await engine.cycle(.due).state == .retired) }
        _ = try await engine.serveWants()
        #expect(heads.value == 1)
        #expect(try await leftOut(phone) == [])
    }

    /// After it has rejoined, the next repair leaves out what the bucket has.
    @Test func rejoins() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        let old = try await machine.store.deviceID()
        _ = try await machine.store.requestOwnRetirement(of: old, isForced: true)
        try await machine.cycle()
        #expect(try await leftOut(machine) == [])
        try await machine.store.requestRejoin(of: old)
        try await machine.cycle()
        #expect(try await machine.store.deviceID() != old)
        #expect(try await leftOut(machine) == [])
        try await repair(machine)
        try await expectAllLeftOut(machine, count: 2)
    }

    /// Whatever stops the step to another bucket, no file is left out there before that has it. An
    /// older version can have written the request while the files were still left out.
    @Test(arguments: [false, true]) func leavesTheBucket(isMerge: Bool) async throws {
        try await stopAtEachStep(files: 2) {
            if isMerge { _ = try await $0.world.synced(targetGraph, newOptions, 50) }
            let machine = try await $0.world.synced(testGraph, oldOptions)
            let origin = try await machine.plan(into: isMerge ? targetGraph : nil).origin
            await machine.set(ConfiguredGraph(origin.to.graph, remote: newOptions, origin: origin))
            try await $0.expectAllLeftOut(machine, count: 2)
            return machine
        }
    }

    /// The app ends between the request and the step, and the iPhone is restored from a backup of
    /// that moment. The step doesn't look at the old bucket again, which the user may delete.
    @Test(arguments: [false, true]) func backupBeforeTheStep(isMerge: Bool) async throws {
        if isMerge { _ = try await world.synced(targetGraph, newOptions, 50) }
        let machine = try await world.synced(testGraph, oldOptions)
        try await expectAllLeftOut(machine, count: 2)
        let files = try await machine.heldFiles()
        let looks = Shared(0)
        world.event.change {
            $0 = {
                guard await machine.read()?.origin != nil else { return }
                looks.change { $0 += 1 }
                let files = try await leftOut(machine)
                #expect(files == [])
            }
        }
        try await machine.ask(into: isMerge ? targetGraph : nil)
        world.event.change { $0 = {} }
        #expect(looks.value > 0)
        #expect(try await machine.store.syncState().remote == testRemote)

        let phone = try await restored(copy: machine.restarted())
        #expect(try await phone.heldFiles() == files)
        try await world.settle([phone])
        let graph = isMerge ? targetGraph : testGraph
        #expect(try await phone.store.syncState().place == GraphPlace(graph, otherRemote))
        for file in files {
            #expect(await world.new.bucket.object(key(file, graph)) != nil)
        }
        try await expectAllLeftOut(phone, count: 2)
    }

    /// A file that can't be taken into the backup again keeps the graph where it is.
    @Test func requestFails() async throws {
        var world = world
        let isFailing = Shared(false)
        world.setBackupMark = { file, isLeftOut in
            if isFailing.value, !isLeftOut { throw POSIXError(.EIO) }
            try Self.setBackupMark(file, isLeftOut)
        }
        let machine = try await world.synced(testGraph, oldOptions)
        let entry = await machine.read()
        isFailing.change { $0 = true }
        await #expect(throws: POSIXError.self) { try await machine.ask(into: nil) }
        #expect(await machine.read() == entry)
        try await machine.addNode()
        try await world.settle([machine])
        #expect(try await machine.store.unsentIDs() == [])
        #expect(try await machine.store.syncState().remote == testRemote)
        isFailing.change { $0 = false }
        try await machine.leave(into: nil)
        #expect(try await machine.store.syncState().remote == otherRemote)
        #expect(try await leftOut(machine) == [])
    }

    /// The files are back in the backup when the step is done, and also if its transaction fails.
    @Test func leavingFails() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        let store = machine.store
        try await store.run(
            "CREATE TEMP TRIGGER stop BEFORE UPDATE ON change BEGIN SELECT RAISE(ABORT, 'stop'); END")
        await #expect(throws: GraphStoreError.self) { try await store.move(to: otherRemote) }
        #expect(try await store.syncState().remote == testRemote)
        #expect(try await leftOut(machine) == [])
        try await repair(machine)
        try await expectAllLeftOut(machine, count: 2)
        try await store.run("DROP TRIGGER stop")
        try await store.move(to: otherRemote)
        #expect(try await leftOut(machine) == [])
    }

    /// The repair finds out which files the bucket has lost.
    @Test func repairFindsALostFile() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        let (lost, kept) = (content(1), content(101)), key = key(content(1))
        try await world.old.bucket.delete(key)
        let isRefused = Shared(true), isSending = Shared(false), isBackBefore = Shared(false)
        world.old.before { request, name in
            guard request == .put, name == key else { return }
            isSending.change { $0 = true }
            if isRefused.value { throw InMemoryObjectStore.Fault(.put).error }
        }
        // The upload can wait for long, so the file is back in the backup before it begins.
        world.commit.change {
            $0 = {
                let isLeftOut = try isLeftOut(lost, of: machine)
                if !isSending.value, !isLeftOut { isBackBefore.change { $0 = true } }
            }
        }
        try await machine.store.requestRepair()
        for _ in 0..<3 { _ = try await machine.cycle() }
        #expect(isBackBefore.value)
        #expect(try await leftOut(machine) == [kept])
        isRefused.change { $0 = false }
        try await repair(machine)
        #expect(await world.old.bucket.object(key) != nil)
        #expect(try await leftOut(machine) == [lost, kept])
    }

    /// The user adds the same content again. Until the bucket is asked, nobody knows whether it still
    /// has the file.
    @Test func addedAgain() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        try await world.old.bucket.delete(key(content(1)))
        try await machine.addFile(1)
        let others = try await leftOut(machine)
        #expect(others == [content(101)])
        try await machine.cycle()
        try await expectAllLeftOut(machine, count: 2)
    }

    /// A copied node names the file without storing it again.
    @Test func namedAgain() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        let key = key(content(1))
        try await world.old.bucket.delete(key)
        try await machine.store.write {
            try $0.setData(.content(hash: content(1), size: 3_000, inline: nil), of: try $0.createNode())
        }
        let puts = Shared(0)
        world.old.before { request, name in
            guard request == .put, name == key else { return }
            puts.change { $0 += 1 }
            let isLeftOut = try isLeftOut(content(1), of: machine)
            #expect(!isLeftOut)
        }
        try await machine.cycle()
        #expect(puts.value == 1)
        try await expectAllLeftOut(machine, count: 2)
    }

    /// The file here is of no use for a program, but may be all that is left.
    @Test func downloadFindsALostFile() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        try await world.old.bucket.delete(key(content(1)))
        let handle = try FileHandle(forWritingTo: machine.store.blobs.url(for: content(1)))
        try handle.write(contentsOf: Data("damaged".utf8))
        try handle.close()
        #expect(try isLeftOut(content(1), of: machine))
        try await machine.store.want(content(1))
        _ = try await machine.device()?.engine.serveWants()
        #expect(try await machine.store.missingFiles() == [content(1)])
        #expect(try await leftOut(machine) == [content(101)])
    }

    /// The bucket stays the same.
    @Test func newDeviceID() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        let old = try await machine.store.deviceID()
        try await machine.store.requestRejoin(of: old)
        try await machine.cycle()
        #expect(try await machine.store.deviceID() != old)
        try await expectAllLeftOut(machine, count: 2)
    }

    /// Another program gets the copy, and may keep it where only the backup has it.
    @Test func copyForAnotherProgram() async throws {
        let machine = try await world.synced(testGraph, oldOptions)
        let node = try await machine.addFile(9)
        try await machine.cycle()
        #expect(try isLeftOut(content(9), of: machine))
        let copy = try #require(
            try await machine.store.copyData(of: node, to: temporaryGraphDirectory("copies")))
        #expect(try !isLeftOut(copy))
        #expect(try isLeftOut(content(9), of: machine))
    }

    // MARK: Graphs without marks

    @Test func localGraph() async throws {
        let machine = try await world.local()
        try await machine.addFile(1)
        #expect(try await leftOut(machine) == [])
    }

    /// A Mac's Time Machine goes by the same mark.
    #if os(macOS)
    @Test func mac() async throws {
        #expect(LogStore.Options.test().setBackupMark == nil)
        let world = World()
        let machine = try await world.synced(testGraph, oldOptions)
        try await machine.store.requestRepair()
        try await world.settle([machine])
        #expect(try await leftOut(machine) == [])
    }
    #endif

    /// Files from before this version stay in the backup until the next repair, which lists the
    /// bucket's files anyway. Each start would cost too much.
    @Test func graphFromBefore() async throws {
        let before = IPhoneBackupTests(isOnIPhone: false)
        let old = try await before.world.synced(testGraph, oldOptions)
        #expect(try await leftOut(old) == [])
        let entry = ConfiguredGraph(testGraph, remote: oldOptions)
        var now = before.world
        now.setBackupMark = Self.setBackupMark
        let machine = try Machine(now, old.copied().store.directory, entry)
        try await machine.cycle()
        #expect(try await leftOut(machine) == [])
        try await machine.store.requestRepair()
        try await now.settle([machine])
        #expect(try await leftOut(machine) == [content(1), content(101)])
    }

    // MARK: Restoring

    /// The iPhone's backup of the graph: what is left out is missing.
    func restored(_ machine: Machine) async throws -> Machine {
        try await restored(copy: machine.copied(ConfiguredGraph(testGraph, remote: oldOptions)))
    }

    func restored(copy: Machine) async throws -> Machine {
        for hash in try await leftOut(copy) {
            try FileManager.default.removeItem(at: copy.store.blobs.url(for: hash))
        }
        return copy
    }

    /// The graph's directory as it is now. Nothing opens it.
    func saved(_ machine: Machine) throws -> URL {
        let copy = temporaryGraphDirectory("saved")
        try FileManager.default.createDirectory(
            at: copy.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: machine.store.directory, to: copy)
        return copy
    }

    /// A backup whose parts the system copied at different moments.
    func restored(database: URL, wal: URL, files: URL) async throws -> Machine {
        let copy = temporaryGraphDirectory("mixed")
        try FileManager.default.createDirectory(at: copy, withIntermediateDirectories: true)
        var parts = try FileManager.default.contentsOfDirectory(atPath: files.path)
            .filter { !$0.hasPrefix("graph.sqlite3") }.map { (files, $0) }
        parts += [(database, "graph.sqlite3"), (wal, "graph.sqlite3-wal")]
        for (from, name) in parts {
            try FileManager.default.copyItem(
                at: from.appending(path: name), to: copy.appending(path: name))
        }
        return try await restored(
            copy: Machine(world, copy, ConfiguredGraph(testGraph, remote: oldOptions)))
    }

    /// Nothing calls the files lost or takes them for deleted, each comes when it is opened, and the
    /// one that the bucket lacked was in the backup and is sent.
    @Test func restoredCopy() async throws {
        let other = try await world.synced(testGraph, oldOptions)
        let phone = try await world.joined(testGraph, oldOptions)
        try await phone.store.want([content(1), content(101)])
        _ = try await phone.device()?.engine.serveWants()
        try await phone.addFile(9)
        let copy = try await restored(phone)
        #expect(try await copy.heldFiles() == [content(9)])
        #expect(try await copy.store.deviceID() == phone.store.deviceID())
        let contents = try await copy.store.contents()

        try await world.settle([copy, other])
        #expect(try await copy.store.contents() == contents)
        #expect(try await other.store.contents() == contents)
        #expect(try await copy.store.notices() == [])
        #expect(await world.old.bucket.object(key(content(9))) != nil)
        #expect(try await copy.heldFiles() == [content(9)])

        try await copy.store.want(content(1))
        _ = try await copy.device()?.engine.serveWants()
        #expect(try copy.store.blobs.isIntact(content(1)))
        try await repair(copy)
        #expect(try await copy.store.repairReport()?.missingFiles == 0)
        #expect(try await copy.store.notices() == [])
        try await expectAllLeftOut(copy, count: 2)
    }

    /// A device that keeps all files fetches them again by itself.
    @Test func restoredCopyThatKeepsAllFiles() async throws {
        let phone = try await world.synced(testGraph, oldOptions)
        try await phone.store.keepAllFiles(true)
        _ = try await phone.device()?.engine.serveWants()
        let copy = try await restored(phone)
        #expect(try await copy.heldFiles() == [])
        #expect(try await copy.cycle()?.error == nil)
        _ = try await copy.device()?.engine.serveWants()
        try await expectAllLeftOut(copy, count: 2)
        #expect(try await copy.store.notices() == [])
    }

    /// Without a checkpoint between the two copies, the graph is as it was at the moment of the WAL.
    /// A file that was sent between them is left out, and the older one doesn't know that the bucket
    /// has it. It comes from there all the same.
    @Test(arguments: [false, true])
    func databaseAndWALOfDifferentMoments(isWALOlder: Bool) async throws {
        let phone = try await world.synced(testGraph, oldOptions)
        await phone.stopEngine()
        try await phone.store.run("PRAGMA wal_checkpoint(TRUNCATE)")
        try await phone.addFile(9)
        let (older, contents) = (try saved(phone), try await phone.store.contents())
        try await phone.cycle()
        #expect(try isLeftOut(content(9), of: phone))
        try await phone.addFile(10)
        let (newer, now) = (try saved(phone), try await phone.store.contents())
        #expect(contents != now)

        let copy = try await restored(
            database: isWALOlder ? newer : older, wal: isWALOlder ? older : newer, files: newer)
        #expect(try await copy.store.contents() == (isWALOlder ? contents : now))
        #expect(try await copy.heldFiles() == (isWALOlder ? [] : [content(10)]))
        #expect(try await copy.store.unsentWithFiles().count == 1)
        try await world.settle([copy])
        #expect(try await copy.store.unsentWithFiles() == [])
        try await copy.store.want(content(9))
        _ = try await copy.device()?.engine.serveWants()
        #expect(try copy.store.blobs.isIntact(content(9)))
        #expect(try await copy.store.notices() == [])
        try await expectAllLeftOut(copy, count: isWALOlder ? 1 : 2)
    }

    /// The database is from before a move, and the file was sent to the new bucket only. It comes from
    /// there once the restored graph has moved too.
    @Test func databaseFromBeforeAMove() async throws {
        let phone = try await world.synced(testGraph, oldOptions)
        try await phone.addFile(9)
        let older = try saved(phone)
        await phone.stopEngine()
        try await phone.store.move(to: otherRemote)
        await phone.set(ConfiguredGraph(testGraph, remote: newOptions))
        try await world.settle([phone])
        try await expectAllLeftOut(phone, count: 3)

        let copy = try await restored(database: older, wal: older, files: saved(phone))
        try await copy.store.want(content(9))
        _ = try await copy.cycle()
        _ = try await copy.device()?.engine.serveWants()
        #expect(try await copy.heldFiles() == [])
        await copy.stopEngine()
        try await copy.store.move(to: otherRemote)
        await copy.set(ConfiguredGraph(testGraph, remote: newOptions))
        try await world.settle([copy])
        try await copy.store.want(content(9))
        _ = try await copy.device()?.engine.serveWants()
        #expect(try copy.store.blobs.isIntact(content(9)))
        #expect(try await copy.store.unsentWithFiles() == [])
    }
}
