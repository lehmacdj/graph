import Darwin
import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphLogStore

/// When a file gets its name (docs/storage-sync-next/blobs.md, The local store).
@Suite struct BlobFlushTests {
    /// The descriptor of the temporary file becomes one that can't be flushed, as on a
    /// disk that fails. All of the content is written, and yet no file has its name.
    @Test func noNameBeforeTheContentIsFlushed() throws {
        let scratch = try Scratch()
        let store = try scratch.store("g")
        let content = Data(repeating: 1, count: 3_000), hash = ContentHash(of: content)
        let writer = try store.blobs.writer()
        try writer.write(content)
        let folder = scratch.root.lastPathComponent
        let file = try #require((0..<getdtablesize()).first { descriptor in
            var path = [CChar](repeating: 0, count: Int(MAXPATHLEN))
            guard fcntl(descriptor, F_GETPATH, &path) == 0 else { return false }
            return path.withUnsafeBufferPointer { String(cString: $0.baseAddress!) }
                .contains("\(folder)/g/blobs/.tmp-")
        })
        var pipes: [Int32] = [0, 0]
        #expect(pipe(&pipes) == 0)
        defer { for end in pipes { close(end) } }
        #expect(dup2(pipes[1], file) == file)

        #expect(throws: GraphStoreError.self) { try writer.finish() }
        #expect(!FileManager.default.fileExists(atPath: store.blobs.url(for: hash).path))
        // The next attempt stores it.
        #expect(try store.blobs.store(content).hash == hash)
        #expect(try store.blobs.isIntact(hash))
    }

    /// Another program may have just created `<aa>` without having flushed that yet. After a power
    /// loss, the whole folder would be gone, and with it the file of a committed change.
    @Test func flushesBlobsIfTheFolderIsThere() throws {
        let store = try Scratch().store("g")
        let folder = try store.blobs.store(Data(repeating: 1, count: 3_000)).hash!.hex.prefix(2)
        let content = try #require((0..<100_000).lazy.map { Data("\($0)".utf8) }.first {
            ContentHash(of: $0).hex.hasPrefix(folder)
        })
        // It can't be opened for a flush, while files can be made and found in it.
        let root = store.blobs.root.path
        #expect(chmod(root, 0o300) == 0)
        defer { chmod(store.blobs.root.path, 0o755) }
        #expect(throws: GraphStoreError.fileSystem(path: root, errno: EACCES)) {
            try store.blobs.store(content)
        }
    }

    /// Someone can have deleted all of `blobs/`. The graph's directory holds the name of the new one.
    @Test func flushesTheNameOfBlobs() throws {
        let store = try Scratch().store("g")
        try FileManager.default.removeItem(at: store.blobs.root)
        #expect(chmod(store.directory.path, 0o300) == 0)
        defer { chmod(store.directory.path, 0o755) }
        #expect(throws: GraphStoreError.fileSystem(path: store.directory.path, errno: EACCES)) {
            try store.blobs.store(Data("a".utf8))
        }
    }

    /// Several files are stored together, and only those fail that can't be.
    @Test func storesSeveral() throws {
        let scratch = try Scratch(), store = try scratch.store("g").blobs
        let contents = (0..<20).map { Data("content \($0)".utf8) }
        let hashes = contents.map(ContentHash.init(of:))
        let there = try #require(try store.store(Data("there".utf8)).hash)
        // A file is where the folder of the first one should be.
        try Data().write(to: store.url(for: hashes[0]).deletingLastPathComponent())
        var files: [(hash: ContentHash, writer: ContentStore.Writer?)] = [(there, nil)]
        for (hash, content) in zip(hashes, contents) {
            let writer = try store.writer(isDownload: true)
            try writer.write(content)
            files.append((hash, writer))
        }
        #expect(Set(store.store(files).keys) == [hashes[0]])
        #expect(try hashes.dropFirst().allSatisfy(store.isIntact))
        files = []
        #expect(try FileManager.default.contentsOfDirectory(atPath: store.root.path)
            .allSatisfy { !$0.hasPrefix(".") })
    }

    /// A transaction may refer to a file only once its name is durable, also if another program
    /// has made it.
    @Test func flushesTheNamesLast() throws {
        let scratch = try Scratch(), store = try scratch.store("g").blobs
        let hash = try #require(try store.store(Data("there".utf8)).hash)
        #expect(chmod(store.root.path, 0o300) == 0)
        defer { chmod(store.root.path, 0o755) }
        #expect(store.store([(hash, nil)]).keys.first == hash)
    }

    /// Another program can delete a file while those before it are stored.
    @Test func goneMeanwhile() throws {
        let scratch = try Scratch(), store = try scratch.store("g").blobs
        let hash = try #require(try store.store(Data("there".utf8)).hash)
        try FileManager.default.removeItem(at: store.url(for: hash))
        #expect(store.store([(hash, nil)]).keys.first == hash)
    }

    /// If the contents can't be flushed, none gets its name.
    @Test func noNamesBeforeTheContentsAreFlushed() throws {
        let scratch = try Scratch(), store = try scratch.store("g").blobs
        var files: [(hash: ContentHash, writer: ContentStore.Writer?)] = []
        for i in 0..<3 {
            let content = Data("content \(i)".utf8), writer = try store.writer()
            try writer.write(content)
            files.append((ContentHash(of: content), writer))
        }
        #expect(chmod(store.root.path, 0o300) == 0)
        defer { chmod(store.root.path, 0o755) }
        #expect(store.store(files).count == 3)
        #expect(files.allSatisfy { !store.contains($0.hash) })
    }
}
