import Foundation
import GraphStore
import Testing
import VectorBytes
@testable import GraphEncryption

/// What the vectors don't cover.
@Suite struct EnvelopeTests {
    let keys = vectors.graph.keys
    let device = DeviceID(hex: "00112233445566778899aabbccddeeff")!

    func blobName(_ content: Data) -> ObjectName {
        .blob(keys.blobTag(ContentHash(of: content)))
    }

    /// Reads content in pieces no longer than `atMost`, recording requests.
    final class Source {
        private let content: Data
        private let atMost: Int
        private(set) var offset = 0
        private(set) var largestRequest = 0

        init(_ content: Data, atMost: Int = .max) {
            self.content = content
            self.atMost = atMost
        }

        func read(_ length: Int) -> Data {
            largestRequest = max(largestRequest, length)
            let piece = content.dropFirst(offset).prefix(min(length, atMost))
            offset += piece.count
            return piece
        }
    }

    // MARK: Pieces

    /// Contents around every boundary, in uneven pieces on both sides.
    @Test(arguments: [0, 1, 65_527, 65_528, 65_529, 131_063, 131_064, 131_065, 200_000])
    func roundTrips(length: Int) throws {
        let content = pattern(length)
        let name = blobName(content)
        let source = Source(content, atMost: 1_777)
        var sealer = try EnvelopeSealer(
            name: name, contentLength: length, keys: keys, read: source.read)
        let announced = sealer.length
        var sealed = Data()
        while let piece = try sealer.next() { sealed += piece }
        #expect(sealed.count == announced)
        #expect(try open(sealed, as: name, keys: keys, pieceLength: 4_999) == content)
    }

    /// Neither side holds more than about a chunk, also where the padding
    /// alone fills chunks.
    @Test func largeObjectsArePiecewise() throws {
        let content = pattern(4 * 1_024 * 1_024 + 1)
        let name = blobName(content)
        let source = Source(content)
        var sealer = try EnvelopeSealer(
            name: name, contentLength: content.count, keys: keys, read: source.read)
        var opener = try EnvelopeOpener(name: name, length: sealer.length, keys: keys)
        var opened = Data()
        var chunks = 0
        while let piece = try sealer.next() {
            chunks += 1
            #expect(piece.count <= EnvelopeHeader.length + Envelope.sealedChunkLength)
            // The sealer never reads ahead of the chunk that it returns.
            #expect(source.offset <= chunks * Envelope.chunkLength)
            // Every chunk is opened as soon as it is complete.
            opened += try opener.open(piece)
            #expect(opened.count
                == min(content.count, chunks * Envelope.chunkLength - Envelope.frameLength))
        }
        try opener.finish()
        #expect(source.largestRequest <= Envelope.chunkLength)
        #expect(opened == content)
        #expect(chunks == 66)
    }

    /// Another opener goes on after any chunk, also one that holds only padding, and in another
    /// envelope too. What comes after the last whole chunk of the file is given again.
    @Test func goesOnAfterAnyChunk() throws {
        let content = pattern(4 * 1_024 * 1_024 + 1)
        let name = blobName(content), other = try keys.seal(content, as: name)
        let sealed = try keys.seal(content, as: name)
        for chunks in 1...66 {
            var first = try EnvelopeOpener(name: name, length: other.count, keys: keys)
            _ = try first.open(
                other.prefix(EnvelopeHeader.length + chunks * Envelope.sealedChunkLength))
            for more in chunks % 11 == 0 ? [0, 1, 65_535] : [0] {
                var opener = try EnvelopeOpener(name: name, length: sealed.count, keys: keys)
                _ = try opener.open(sealed.prefix(EnvelopeOpener.firstChunkEnd))
                #expect(opener.contentLength == content.count)
                opener.skip(to: first.opened + more)
                #expect(opener.received
                    == EnvelopeHeader.length + min(chunks, 65) * Envelope.sealedChunkLength)
                let place = opener.contentOpened
                let rest = try opener.open(sealed.dropFirst(opener.received))
                try opener.finish()
                #expect(rest == content.dropFirst(place))
                #expect(place == min(min(chunks, 65) * 65_536 - 8, content.count))
            }
        }
    }

    @Test func everyWriteDrawsANewSalt() throws {
        let content = CBOR.array([
            .unsigned(1), .bytes(keys.graph.bytes), .bytes(device.bytes),
        ]).encoded()
        for name in [blobName(content), .status(device), .directory] {
            let first = try keys.seal(content, as: name)
            let second = try keys.seal(content, as: name)
            #expect(try EnvelopeHeader(of: first, expecting: name.kind).salt
                != EnvelopeHeader(of: second, expecting: name.kind).salt)
            #expect(first.suffix(from: EnvelopeHeader.length)
                != second.suffix(from: EnvelopeHeader.length))
        }
    }

    // MARK: Content that changes while it is sealed

    @Test(arguments: [
        ("altered", pattern(199_999) + [0]), ("shorter", pattern(199_999)),
        ("longer", pattern(200_001)),
    ])
    func abandonsChangedContent(_ change: String, _ changed: Data) throws {
        var sealer = try EnvelopeSealer(
            name: blobName(pattern(200_000)), contentLength: 200_000, keys: keys,
            read: Source(changed).read)
        var sealedLength = 0
        var error: (any Error)?
        do {
            while let piece = try sealer.next() { sealedLength += piece.count }
        } catch let thrown { error = thrown }
        #expect(error as? SealingError == .contentChanged)
        // The upload is still incomplete, and can't be resumed by mistake.
        #expect(sealedLength < sealer.length)
        var again: (any Error)?
        do { _ = try sealer.next() } catch let thrown { again = thrown }
        #expect(again as? SealingError == .contentChanged)
    }

    @Test func doesNotSealUnderAnotherName() throws {
        for name in vectors.envelopes.compactMap({ ObjectName(path: $0.objectName) }) {
            #expect(throws: SealingError.contentChanged) {
                try keys.seal(Data("other".utf8), as: name)
            }
        }
    }

    // MARK: Junk

    /// A changed byte anywhere is refused, and so is a cut anywhere.
    @Test func everyByteCounts() throws {
        let content = Data("content".utf8)
        let name = blobName(content)
        let sealed = try keys.seal(content, as: name)
        for index in sealed.indices {
            var changed = sealed
            changed[index] ^= 0x80
            #expect(throws: JunkObject.self) { try keys.open(changed, as: name) }
            #expect(throws: JunkObject.self) { try keys.open(sealed.prefix(index), as: name) }
        }
        #expect(throws: JunkObject.self) { try keys.open(sealed + [0], as: name) }
    }

    /// The first chunk is enough to notice it, so nothing after it is needed.
    @Test func movedObjectFailsAtItsFirstChunk() throws {
        let content = pattern(1_000_000)
        let sealed = try keys.seal(content, as: blobName(content))
        var opener = try EnvelopeOpener(
            name: blobName(Data()), length: sealed.count, keys: keys)
        let firstChunk = EnvelopeHeader.length + Envelope.sealedChunkLength
        #expect(try opener.open(sealed.prefix(firstChunk - 1)).isEmpty)
        #expect(throws: JunkObject.chunkDoesNotOpen(index: 0)) {
            try opener.open(sealed[firstChunk - 1..<firstChunk])
        }
    }

    /// Seals a record as another program might, without the sealer's checks,
    /// and opens it.
    func openRecord(_ record: CBOR, as name: ObjectName) throws -> Data {
        try keys.open(sealWithoutCheck(record.encoded(), as: name, keys: keys), as: name)
    }

    @Test func recordsNameTheirGraphAndDevice() throws {
        let graph = CBOR.bytes(keys.graph.bytes), device = CBOR.bytes(device.bytes)
        let otherGraph = CBOR.bytes(Data(count: 16))
        let status = ObjectName.status(self.device)
        _ = try openRecord(.array([.unsigned(1), graph, device]), as: status)
        _ = try openRecord(.array([.unsigned(1), graph]), as: .directory)
        for (record, name) in [
            (CBOR.array([.unsigned(1), otherGraph, device]), status),
            (.array([.unsigned(1), graph, otherGraph]), status),
            (.array([.unsigned(1), graph]), status),
            (.array([.text("1"), graph, device]), status),
            (.array([.unsigned(1), otherGraph]), .directory),
            (.array([]), .directory),
            (.text("directory"), .directory),
        ] {
            #expect(throws: JunkObject.contentDoesNotMatchName) {
                try openRecord(record, as: name)
            }
        }
    }

    /// Calling it junk would let an old program rebuild a newer directory.
    @Test func recordsOfALaterVersionAreNotJunk() throws {
        let later = CBOR.array([.unsigned(300), .text("something else")])
        #expect(try openRecord(later, as: .directory) == later.encoded())
        #expect(try openRecord(later, as: .status(device)) == later.encoded())
    }

    /// A later element may be anything, also what the operation codec refuses.
    @Test func laterElementsAreIgnored() throws {
        var deep = CBOR.null
        for _ in 0...CBOR.maximumDepth { deep = .array([deep]) }
        let record = CBOR.array([.unsigned(1), .bytes(keys.graph.bytes), .array([]), deep])
        #expect(try openRecord(record, as: .directory) == record.encoded())
    }

    // MARK: Transfers

    @Test func incompleteTransfersAreNotJunk() throws {
        let content = pattern(100_000)
        let name = blobName(content)
        let sealed = try keys.seal(content, as: name)
        var opener = try EnvelopeOpener(name: name, length: sealed.count, keys: keys)
        #expect(try opener.open(sealed.dropLast()).count == Envelope.chunkLength - 8)
        #expect(throws: WrongTransferLength(
            expected: sealed.count, received: sealed.count - 1)
        ) { try opener.finish() }
        #expect(throws: WrongTransferLength.self) { try opener.open(Data([0, 0])) }
    }

    @Test func junkStaysJunk() throws {
        let content = pattern(100_000)
        let name = blobName(content)
        var sealed = try keys.seal(content, as: name)
        sealed[100] ^= 1
        var opener = try EnvelopeOpener(name: name, length: sealed.count, keys: keys)
        for _ in 0..<2 {
            #expect(throws: JunkObject.chunkDoesNotOpen(index: 0)) { try opener.open(sealed) }
        }
        #expect(throws: JunkObject.chunkDoesNotOpen(index: 0)) { try opener.finish() }
    }

    // MARK: Names

    @Test func refusesOtherSpellingsOfNames() {
        let zero = String(repeating: "0", count: 19)
        let tag = String(repeating: "ab", count: 16)
        let segments = "ops/v1/\(device.hex)/"
        #expect(ObjectName(path: "\(segments)\(zero)2-\(zero)1-\(tag).seg") != nil)
        for path in [
            "\(segments)\(zero)2-\(zero)0-\(tag).seg",  // positions start at 1
            "\(segments)\(zero)1-\(zero)2-\(tag).seg",  // the last comes first
            "\(segments)2-1-\(tag).seg",
            "\(segments)\(zero)2-\(zero)1-\(tag.uppercased()).seg",
            "\(segments)\(zero)2-\(zero)1-\(tag).snap",
            "\(segments)\(zero)2-\(zero)1-\(tag)",
            "ops/v2/\(device.hex)/\(zero)2-\(zero)1-\(tag).seg",
            "\(segments)99999999999999999999-\(zero)1-\(tag).seg",
            "blobs/v1/\(tag)",
            "devices/v1/\(device.hex.uppercased())",
            "devices/v1/Directory",
            "devices/v2/directory",
            "snapshots/v1/\(zero)1-\(tag).snap",
            "/devices/v1/directory",
            "",
        ] {
            #expect(ObjectName(path: path) == nil, "\(path)")
        }
    }

    // MARK: Keys

    @Test func storedKeyMustMatchItsName() throws {
        let bytes = keys.key.bytes
        let stored = try GraphKeys(graph: keys.graph, storedKey: bytes, id: keys.id)
        #expect(stored.key == keys.key)
        let invalid = InvalidKeyItem(graph: keys.graph, id: keys.id)
        for data in [Data(), bytes.dropLast(), bytes + [0], Data(count: 32)] {
            #expect(throws: invalid) {
                try GraphKeys(graph: keys.graph, storedKey: data, id: keys.id)
            }
        }
    }

    /// So that nobody sees that two graphs hold the same file. The others have another key or
    /// another id.
    @Test func namesDifferBetweenGraphs() {
        let hash = ContentHash(of: Data("a file".utf8))
        let tags = ([keys] + vectors.otherGraphs.map(\.keys)).map { $0.blobTag(hash) }
        #expect(tags.count == 3)
        #expect(Set(tags).count == tags.count)
    }

    @Test func headerNamesTheKey() throws {
        let other = vectors.otherGraphs[0].keys
        let sealed = try other.seal(Data(), as: .blob(other.blobTag(ContentHash(of: Data()))))
        #expect(try EnvelopeHeader(of: sealed, expecting: .blob).keyID == other.id)
    }

    @Test func keyCodeSpellings() throws {
        let code = keys.key.code
        let body = code.dropFirst(4)
        for spelling in [
            "\t" + code.replacingOccurrences(of: "-", with: "-\n") + "\r\n",
            "gkl-\(body)", "GKI \(body)",
        ] {
            #expect(try GraphKey(code: spelling) == keys.key)
        }
    }

    /// What is wrong, without a word of the code: the message is the same for another one.
    @Test func whatIsWrongWithAKeyCode() throws {
        for key in [keys.key, try .random()] {
            let code = key.code
            let body = String(code.dropFirst(4))
            let mistyped = String(code.dropLast(5)) + String(code.suffix(5).map { $0 == "0" ? "1" : "0" })
            for (text, problem) in [
                (body, .prefix), ("gk2-\(body)", .prefix), ("", .prefix), ("gk1-", .length(3)),
                (String(code.dropLast()), .length(57)), (code + "0", .length(59)),
                (code + "\n" + code, .length(116)), (mistyped, .check),
                (code + "u", .character), (code + "!", .character), ("é" + code, .character),
                (code.replacing("-", with: "_"), .character),
            ] as [(String, InvalidKeyCode)] {
                #expect(throws: problem) { try GraphKey(code: text) }
            }
        }
        #expect("\(InvalidKeyCode.length(57))" == "This isn't a valid key code: it has 57 letters and "
            + "digits, and a code has 58: \"gk1-\" and then 11 groups of 5 (invalid-key-code)")
    }

    @Test func randomKeysHaveCodes() throws {
        for _ in 0..<100 {
            let key = try GraphKey.random()
            #expect(try GraphKey(code: key.code) == key)
        }
    }

    /// A key or salt of which a part always stays the same is easier to guess or comes twice, and
    /// everything still opens.
    @Test func everyByteIsRandom() throws {
        let name = blobName(Data())
        let keyBytes = try (0..<64).map { _ in try GraphKey.random().bytes }
        let salts = try (0..<64).map { _ in
            try EnvelopeHeader(of: keys.seal(Data(), as: name), expecting: .blob).salt
        }
        for values in [keyBytes, salts] {
            for i in 0..<32 { #expect(Set(values.map { $0[$0.startIndex + i] }).count > 1) }
        }
    }

    @Test func keysAreNotPrinted() {
        var text = "\(keys) \(keys.key)"
        dump(keys, to: &text)
        dump(keys.encryptionKey, to: &text)
        for secret in [keys.key.secret, keys.encryptionKey, keys.nameKey] {
            let bytes = secret.withUnsafeBytes { Data($0) }
            #expect(!text.contains(bytes.hexString))
            #expect(!text.contains(bytes.prefix(4).map(String.init).joined(separator: ", ")))
        }
        #expect(text.contains("GraphKey(hidden)"))
    }
}
