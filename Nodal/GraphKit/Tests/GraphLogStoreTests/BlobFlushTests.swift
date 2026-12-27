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
}
