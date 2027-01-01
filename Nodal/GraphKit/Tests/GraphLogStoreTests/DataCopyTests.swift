import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

@Suite struct DataCopyTests {
    private let scratch: Scratch
    private let store: LogStore

    init() async throws {
        scratch = try Scratch()
        store = try scratch.store("g")
        try await store.ensureSystemNodes()
    }

    private func copy(_ number: Int) async throws -> URL? {
        try await store.copyData(
            of: node(number), to: scratch.root.appending(path: UUID().uuidString))
    }

    private func set(_ data: Data, _ number: Int) async throws -> ContentHash {
        let content = try store.content(data)
        try await store.edit { try $0.setData(content, of: node(number)) }
        return try #require(content.hash)
    }

    /// Whoever saves over the copy is told that it can't be written, for data in either place.
    @Test(arguments: [3, 3_000]) func copiesCannotBeWritten(size: Int) async throws {
        _ = try await set(Data(repeating: 65, count: size), 1)
        let copy = try #require(try await copy(1))
        #expect(!FileManager.default.isWritableFile(atPath: copy.path))
    }

    @Test func copiesAreNotTheGraphsFile() async throws {
        let data = Data(repeating: 65, count: 3_000)
        let hash = try await set(data, 1)
        let copy = try #require(try await copy(1))
        #expect(copy.lastPathComponent == "\(node(1).text).txt")
        #expect(try Data(contentsOf: copy) == data)
        #expect(FileID(copy.path) != FileID(store.blobs.url(for: hash).path))
        // also if another program makes it writable first
        try FileManager.default.setAttributes([.posixPermissions: 0o644], ofItemAtPath: copy.path)
        let handle = try FileHandle(forWritingTo: copy)
        try handle.write(contentsOf: Data("other".utf8))
        try handle.close()
        #expect(try store.blobs.read(hash) == data)
    }

    @Test func dataThatCannotBeCopied() async throws {
        #expect(try await copy(1) == nil)
        let hash = try await set(Data(repeating: 65, count: 3_000), 1)
        try Data("damaged".utf8).write(to: store.blobs.url(for: hash))
        await #expect(throws: LogStoreError.blobMissing(hash)) { try await copy(1) }
    }

    @Test func damagedDataInTheDatabase() async throws {
        let hash = try await set(Data("right".utf8), 1)
        try await store.damageData(hash, Data("wrong".utf8))
        await #expect(throws: LogStoreError.inlineDataDamaged(hash)) { try await copy(1) }
        try await store.damageData(hash, Data("right".utf8))
        #expect(try await copy(1) != nil)
    }

    /// Another version has the same content without its bytes. Its file may be missing, and a
    /// rebuild would bring the bytes back, unless a copy without them has replaced them.
    @Test(arguments: [false, true])
    func aFileIsNotTakenForDamagedData(isFirst: Bool) async throws {
        let right = Data("right".utf8), hash = ContentHash(of: right)
        let versions = [DataContent.inline(right), .content(hash: hash, size: 5, inline: nil)]
        try await store.receive(
            try (isFirst ? versions.reversed() : versions).enumerated().map { index, content in
                try operation(
                    wall: 1_760_000_000_000 + Int64(index),
                    [.setData(node(1), content, replaces: [])])
            })
        _ = try store.blobs.store(right)
        #expect(try await copy(1) != nil)
        try await store.run(
            """
            UPDATE data SET inline = x'00'
            WHERE hash = x'\(hash.hex)' AND inline IS NOT NULL
            """)
        await #expect(throws: LogStoreError.inlineDataDamaged(hash)) { try await copy(1) }
    }

    @Test func namesHaveTheExtensionOfTheType() async throws {
        let png = Data(base64Encoded: "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==")!
        let texts: [(Data, extension: String)] = [
            (Data("hello".utf8), "txt"), (Data("https://example.com".utf8), "uri"),
            (Data("# T\n- a\n- b".utf8), "md"), (png, "png"), (Data([0xff, 0, 0xfe]), "data"),
        ]
        for (index, (data, name)) in texts.enumerated() {
            _ = try await set(data, index)
            #expect(try await copy(index)?.pathExtension == name)
        }
        // Of a large text only the start is read, which can end in a character or a URL.
        let large: [(Data, extension: String)] = [
            (Data(repeating: 65, count: 70_000) + [0xff], "txt"),
            (Data(String(repeating: "€", count: 30_000).utf8), "txt"),
            (Data(String(repeating: "https://example.com/\r\n", count: 5_000).utf8), "uri"),
            (Data(repeating: 65, count: 70_000 - 5_000) + Data(repeating: 0xff, count: 5_000), "data"),
        ]
        for (index, (data, name)) in large.enumerated() {
            _ = try await set(data, 10 + index)
            #expect(try await copy(10 + index)?.pathExtension == name)
        }
        // a stated type counts unless the data is an image
        let (longest, tooLong) = (String(repeating: "1", count: 20), String(repeating: "0", count: 21))
        try await store.edit { graph in
            try graph.insertEdge(from: SystemNodes.mimeTypes, .text("audio"), to: node(20))
            try graph.insertEdge(from: node(20), .text("mpeg"), to: node(21))
            for name in ["a b", tooLong, longest, "mp3"] {
                try graph.insertEdge(from: SystemNodes.fileExtensions, .text(name), to: node(21))
            }
            for member in [3, 4] {
                try graph.insertEdge(from: node(21), .node(SystemNodes.member), to: node(member))
            }
        }
        #expect(try await copy(3)?.pathExtension == "png")
        #expect(try await copy(4)?.pathExtension == "mp3")
        // the usual extension was removed, and the first two can't be in a name
        try await store.edit { graph in
            try graph.removeEdge(
                from: SystemNodes.fileExtensions, .plain(text: "mp3"), to: node(21))
        }
        #expect(try await copy(4)?.pathExtension == longest)
    }
}
