import Foundation
import GraphEncryption
@testable import GraphLogStore
import GraphStore
@testable import GraphSync
import Testing

@Suite(.removingGraphs) struct FileSystemObjectStoreTests {
    func makeStore(pageSize: Int = 1000) -> FileSystemObjectStore {
        FileSystemObjectStore(
            endpoint: temporaryGraphDirectory("remote"), bucket: "bucket", pageSize: pageSize)!
    }

    @Test func listingSemanticsMatchTheInMemoryStore() async throws {
        let keys = ["p/a/1", "p/a/2", "p/b/1", "p/c", "p/d/x/y", "q/z", "p/a", ".hidden/k"]
        let files = makeStore(pageSize: 2)
        let memory = InMemoryObjectStore(pageSize: 2)
        try await files.create()
        for key in keys.shuffled() {
            try await files.put(key, .data(Data(key.utf8)))
            try await memory.put(key, .data(Data(key.utf8)))
        }
        for prefix in ["", "p/", "p/a", "q/", "r/", ".hidden/"] {
            for delimiter in [nil, "/"] {
                for startAfter in [nil, "p/a", "p/a/2", "p/b/", "p/c", "z"] {
                    let a = try await files.listAll(
                        prefix: prefix, delimiter: delimiter, startAfter: startAfter)
                    let b = try await memory.listAll(
                        prefix: prefix, delimiter: delimiter, startAfter: startAfter)
                    #expect(a.objects.map(\.key) == b.objects.map(\.key), "\(prefix) \(String(describing: delimiter))")
                    #expect(a.commonPrefixes == b.commonPrefixes)
                }
            }
        }
        let delimited = try await files.listAll(prefix: "p/", delimiter: "/")
        #expect(delimited.commonPrefixes == ["p/a/", "p/b/", "p/d/"])
        #expect(delimited.objects.map(\.key) == ["p/a", "p/c"])
        let first = try await files.list(
            prefix: "p/", delimiter: nil, startAfter: nil, continuationToken: nil, maxKeys: nil)
        #expect(first.objects.map(\.key) == ["p/a", "p/a/1"])
        let second = try await files.list(
            prefix: "p/", delimiter: nil, startAfter: nil,
            continuationToken: first.nextContinuationToken, maxKeys: 1)
        #expect(second.objects.map(\.key) == ["p/a/2"])
    }

    @Test func objects() async throws {
        let store = makeStore()
        try await store.create()
        #expect(try await store.listAll(prefix: "").objects.isEmpty)
        try await store.delete("k")
        try await store.put("k", .data(Data("one".utf8)))
        try await store.put("odd %2F key/ü", .data(Data()))
        try await store.put(".a/.b.c", .data(Data()))
        let odd = try await store.listAll(prefix: "odd").objects
        #expect(odd.map(\.key) == ["odd %2F key/ü"])
        #expect(odd.map(\.size) == [0])
        try await store.delete("k")
        // No temporary files are left behind or listed.
        let names = try FileManager.default.contentsOfDirectory(atPath: store.directory.path)
        #expect(names.sorted() == ["%2Ea%2F.b.c", ".lock", "odd %252F key%2Fü"])
    }

    /// Another device lists and reads while a large object is written.
    @Test func objectsAreWholeOrAbsent() async throws {
        let store = makeStore()
        try await store.create()
        let content = Data(repeating: 1, count: 30_000_000)
        let isWritten = Shared(false)
        async let writing: Void = {
            defer { isWritten.change { $0 = true } }
            for _ in 0..<5 { try await store.put("k", .data(content)) }
        }()
        while !isWritten.value {
            for object in try await store.listAll(prefix: "").objects {
                #expect(object.key == "k" && object.size == 30_000_000)
            }
            let object = try await store.get("k")
            #expect(object == nil || object?.data == content)
        }
        try await writing
    }

    /// Its drive isn't connected. There can be an empty directory in its place.
    @Test(arguments: [false, true]) func bucketThatIsGone(hasMountPoint: Bool) async throws {
        let files = FileManager.default, store = makeStore()
        let parent = store.directory.deletingLastPathComponent()
        let aside = parent.deletingLastPathComponent().appending(path: "aside")
        func expectMissing(_ request: () async throws -> Void) async {
            await #expect(throws: ObjectStoreError.folderMissing(store.directory.path)) {
                try await request()
            }
        }
        func expectAllMissing() async throws {
            await expectMissing { try await store.put("k", .data(Data())) }
            await expectMissing { _ = try await store.get("k") }
            await expectMissing {
                _ = try await store.get("k", range: 0..<1, of: ETag(rawValue: "x"))
            }
            await expectMissing { _ = try await store.head("k") }
            await expectMissing { try await store.delete("k") }
            await expectMissing { _ = try await store.listAll(prefix: "") }
            #expect(files.fileExists(atPath: parent.path) == hasMountPoint)
            let inside = try? files.contentsOfDirectory(atPath: store.directory.path)
            #expect(inside == (hasMountPoint ? [] : nil))
        }
        func putMountPoint() throws {
            guard hasMountPoint else { return }
            try files.createDirectory(at: store.directory, withIntermediateDirectories: true)
        }
        try putMountPoint()
        try await expectAllMissing()
        try await store.create()
        try await store.put("k", .data(Data("one".utf8)))

        try files.moveItem(at: parent, to: aside)
        try putMountPoint()
        try await expectAllMissing()
        if hasMountPoint { try files.removeItem(at: parent) }
        try files.moveItem(at: aside, to: parent)
        #expect(try await store.get("k")?.data == Data("one".utf8))
    }

    /// Changes something after a put has found the bucket and before it writes.
    private func put(
        in store: FileSystemObjectStore, meanwhile change: () throws -> Void
    ) async throws {
        let lock = open(store.directory.appending(path: ".lock").path, O_RDWR)
        try #require(lock >= 0 && flock(lock, LOCK_EX) == 0)
        func isLock(_ fd: Int32) -> Bool {
            var own = stat(), other = stat()
            return fstat(lock, &own) == 0 && fstat(fd, &other) == 0
                && (own.st_dev, own.st_ino) == (other.st_dev, other.st_ino)
        }
        let put = Task { try await store.put("k", .data(Data())) }
        while (0..<getdtablesize()).count(where: isLock) < 2 {
            try await Task.sleep(for: .milliseconds(5))
        }
        try change()
        close(lock)
        _ = try await put.value
    }

    /// Another bucket can be in its place then.
    @Test(.timeLimit(.minutes(1)), arguments: [false, true])
    func bucketThatGoesDuringAPut(hasAnother: Bool) async throws {
        let files = FileManager.default, store = makeStore()
        let parent = store.directory.deletingLastPathComponent()
        let another = FileSystemObjectStore(directory: parent.appending(path: "another"))
        try await store.create()
        try await another.create()
        await #expect(throws: ObjectStoreError.folderMissing(store.directory.path)) {
            try await put(in: store) {
                try files.moveItem(at: store.directory, to: parent.appending(path: "aside"))
                if hasAnother { try files.moveItem(at: another.directory, to: store.directory) }
            }
        }
        #expect(files.fileExists(atPath: store.directory.path) == hasAnother)
    }

    /// A link lets `.lock` go without the rest, as if the bucket went right after the write.
    @Test(.timeLimit(.minutes(1)), arguments: [false, true])
    func bucketThatGoesAfterAPut(isThere: Bool) async throws {
        let files = FileManager.default, store = makeStore()
        let elsewhere = FileSystemObjectStore(
            directory: store.directory.deletingLastPathComponent().appending(path: "elsewhere"))
        try await elsewhere.create()
        try files.createDirectory(at: store.directory, withIntermediateDirectories: true)
        try files.createSymbolicLink(
            at: store.directory.appending(path: ".lock"),
            withDestinationURL: elsewhere.directory.appending(path: ".lock"))
        let path = store.directory.path
        let expected: ObjectStoreError = isThere
            ? .folderNotPermitted(path, errno: EACCES) : .folderMissing(path)
        await #expect(throws: expected) {
            try await put(in: store) {
                if isThere {
                    chmod(elsewhere.directory.path, 0)
                } else {
                    try files.removeItem(at: elsewhere.directory)
                }
            }
        }
        chmod(elsewhere.directory.path, 0o755)
        #expect(files.fileExists(atPath: path + "/k"))
        #expect(expected.mayHaveWritten)
    }

    @Test func bucketWithoutPermission() async throws {
        let files = FileManager.default, store = makeStore()
        try await store.create()
        try await store.put("k", .data(Data()))
        let text = "Could not use the bucket in \(store.directory.path): its permissions are wrong, "
            + "or the drive that it is on isn't connected (errno 13)"
        func set(_ mode: Int, of directory: URL) throws {
            try files.setAttributes([.posixPermissions: mode], ofItemAtPath: directory.path)
        }
        for mode in [0o555, 0] {
            try set(mode, of: store.directory)
            await #expect {
                try await store.put("k", .data(Data()))
            } throws: { describe($0) == text }
        }
        await #expect { try await store.listAll(prefix: "") } throws: { describe($0) == text }
        try set(0o755, of: store.directory)
        #expect(try await store.head("k") != nil)

        let parent = store.directory.deletingLastPathComponent()
        try files.removeItem(at: store.directory)
        try set(0o555, of: parent)
        await #expect { try await store.create() } throws: { describe($0) == text }
        try set(0o755, of: parent)
    }

    /// Edits made meanwhile wait, and nothing counts as missing. The place of the drive can be
    /// one where anybody can make a directory.
    @Test(arguments: [true, false]) func driveThatIsAway(isPlaceWritable: Bool) async throws {
        let files = FileManager.default, clock = TimeBox()
        let root = temporaryGraphDirectory("volumes")
        let drive = root.appending(path: "drive")
        let aside = root.deletingLastPathComponent().appending(path: "aside")
        let bucket = FileSystemObjectStore(directory: drive.appending(path: "b"))
        try await bucket.create()
        let device = try await TestDevice(bucket, clock), store = device.store
        func cycles(_ count: Int, _ step: Duration) async throws {
            for _ in 0..<count {
                _ = try await device.engine.completeCycle(.due)
                clock.advance(by: step)
            }
        }
        func expectNothingMissing() async throws {
            #expect(try await store.missingChangesHeld() == 0)
            #expect(try await store.missingFiles() == [])
            #expect(try await store.notices() == [])
        }
        func addFile(_ byte: UInt8) async throws -> ContentHash {
            let content = try store.content(Data(repeating: byte, count: 3_000))
            try await store.write { try $0.setData(content, of: try $0.createNode()) }
            return content.hash!
        }
        let wanted = try await addFile(1)
        try await cycles(4, .seconds(310))
        #expect(try await store.unsentChanges().count == 0)

        try files.moveItem(at: drive, to: aside)
        if !isPlaceWritable { chmod(root.path, 0o555) }
        defer { chmod(root.path, 0o755) }
        _ = try await addFile(2)
        try files.removeItem(at: store.blobs.url(for: wanted))
        try await store.want(wanted)
        _ = try await device.engine.serveWants()
        try await cycles(3, .seconds(310))
        try await cycles(3, .seconds(86_400))
        let errors = try await store.syncState().lastErrors
        #expect(!errors.isEmpty)
        for error in errors {
            #expect(error.hasSuffix("(bucket-folder-missing)"))
            #expect(GraphSyncState.isPassing(error))
        }
        let want = try await store.want(for: wanted)
        #expect(want?.error?.contains("(bucket-folder-missing)") == true && want?.attempts == 0)
        #expect(try await store.unsentChanges().count == 1)
        try await expectNothingMissing()
        #expect(try files.contentsOfDirectory(atPath: root.path) == [])

        chmod(root.path, 0o755)
        try files.moveItem(at: aside, to: drive)
        try await cycles(3, .seconds(3_600))
        try await cycles(3, .seconds(86_400))
        #expect(try await store.syncState().lastErrors == [])
        #expect(try await store.unsentChanges().count == 0)
        try await expectNothingMissing()
        _ = try await device.engine.serveWants()
        #expect(store.blobs.contains(wanted))
        let other = try await TestDevice(bucket, clock)
        _ = try await other.engine.completeCycle()
        #expect(try await other.store.changeIDs() == store.changeIDs())
    }

    @Test func endpoints() {
        let store = FileSystemObjectStore(endpoint: URL(string: "file:///tmp/r")!, bucket: "b")
        #expect(store?.directory.path == "/tmp/r/b")
        #expect(FileSystemObjectStore(
            endpoint: URL(string: "https://example.com")!, bucket: "b") == nil)
    }
}
