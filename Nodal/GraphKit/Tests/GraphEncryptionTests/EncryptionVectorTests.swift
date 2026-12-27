import CryptoKit
import Foundation
import GraphLog
import GraphStore
import Testing
@testable import GraphEncryption

/// Every vector in encryption.json.
@Suite struct EncryptionVectorTests {
    let keys = vectors.graph.keys

    @Test func derivations() {
        #expect(vectors.otherGraphs.count == 2)
        for graph in [vectors.graph] + vectors.otherGraphs {
            let keys = graph.keys
            #expect(keys.id.hex == graph.keyId)
            #expect(keys.encryptionKey == SymmetricKey(data: Data(hex: graph.encryptionKey)!))
            #expect(keys.nameKey == SymmetricKey(data: Data(hex: graph.nameKey)!))
        }
    }

    @Test func paddedLengths() {
        #expect(vectors.padme.count == 17)
        for pair in vectors.padme { #expect(Envelope.padme(pair[0]) == pair[1]) }
    }

    @Test func tags() throws {
        for vector in vectors.names.contentTags {
            #expect(vector.kind == ObjectKind.segment.rawValue)  // no other kind has one
            var tagger = keys.segmentTagger
            let content = try #require(Data(hex: vector.content))
            for byte in content { tagger.update([byte]) }
            #expect(tagger.contentTag.hexString == vector.tag)
        }
        for vector in vectors.names.blobTags {
            let hash = try #require(ContentHash(hex: vector.hash))
            #expect(keys.blobTag(hash).hex == vector.tag)
        }
    }

    @Test(arguments: vectors.names.segmentNames)
    func segmentName(_ vector: EncryptionVectors.Names.SegmentName) throws {
        let name = ObjectName(path: vector.objectName)
        guard vector.outcome == "valid" else {
            #expect(name == nil)
            return
        }
        #expect(name == .segment(
            device: try #require(DeviceID(hex: vector.device!)),
            positions: vector.first!...vector.last!,
            tag: try #require(TagPrefix(hex: vector.tagPrefix!))))
        #expect(name?.path == vector.objectName)
    }

    @Test(arguments: vectors.envelopes)
    func sealsAndOpens(_ vector: EncryptionVectors.Envelope) throws {
        let name = try #require(ObjectName(path: vector.objectName))
        #expect(name.path == vector.objectName)
        #expect(name.kind.rawValue == vector.kind)
        let content = try vector.content.bytes()
        if let hash = vector.content.sha256 { #expect(ContentHash(of: content).hex == hash) }

        let sealed = try vector.sealed(with: keys)
        #expect(sealed.count == vector.length)
        #expect(ContentHash(of: sealed).hex == vector.sha256)
        if let envelope = vector.envelope { #expect(sealed.hexString == envelope) }

        #expect(try keys.open(sealed, as: name) == content)
        for pieceLength in [1_000, 65_552, 65_605] {
            #expect(try open(sealed, as: name, keys: keys, pieceLength: pieceLength) == content)
        }
    }

    /// The name that a writer computes from the content is the vector's.
    @Test(arguments: vectors.envelopes)
    func namesFromContent(_ vector: EncryptionVectors.Envelope) throws {
        let content = try vector.content.bytes()
        let computed: ObjectName
        switch try #require(ObjectName(path: vector.objectName)) {
        case .segment(let device, let positions, _):
            var tagger = keys.segmentTagger
            tagger.update(content)
            computed = .segment(device: device, positions: positions, tag: tagger.tagPrefix)
        case .blob: computed = .blob(keys.blobTag(ContentHash(of: content)))
        case .status(let device): computed = .status(device)
        case .directory: computed = .directory
        }
        #expect(computed.path == vector.objectName)
    }

    @Test(arguments: vectors.refused)
    func refuses(_ vector: EncryptionVectors.Refused) throws {
        let name = try #require(ObjectName(path: vector.objectName))
        let object = try vector.object()
        switch vector.outcome {
        case "junk" where vector.objectName.hasPrefix("devices/") && object.count > 1_048_576:
            // It is never fetched, so the reader of the bucket refuses it
            // (RemoteGraphTests), and not this one.
            #expect(vector.step == 1)
        case "another-key":
            let found = vectors.otherGraphs[0].keys.id
            #expect(vector.step == JunkObject.otherKey(found).step)
            #expect(name == .directory)
            #expect(throws: JunkObject.otherKey(found)) { try keys.open(object, as: name) }
            #expect(throws: JunkObject.otherKey(found)) {
                try open(object, as: name, keys: keys, pieceLength: 1_000)
            }
        case "junk":
            let whole = #expect(throws: JunkObject.self) { try keys.open(object, as: name) }
            #expect(whole?.step == vector.step)
            let inPieces = #expect(throws: JunkObject.self) {
                try open(object, as: name, keys: keys, pieceLength: 1_000)
            }
            #expect(inPieces?.step == vector.step)
        case "invalid-segment":
            // The envelope is good, and the segment inside is another one.
            guard case .segment(let device, let positions, _) = name else {
                Issue.record("not a segment name")
                return
            }
            let verdict = try LogSegment.read(
                ByteSource(keys.open(object, as: name)), graph: keys.graph, device: device,
                positions: positions)
            #expect(verdict == .invalid(reason: "Its name gives another device or range"))
        default:
            Issue.record("unknown outcome \(vector.outcome)")
        }
    }

    @Test func keyCode() throws {
        let key = try #require(GraphKey(bytes: Data(hex: vectors.keyCodes.key)!))
        #expect(key.code == vectors.keyCodes.code)
        #expect(try GraphKey(code: vectors.keyCodes.code) == key)
    }

    @Test(arguments: vectors.keyCodes.accepted)
    func acceptsKeyCode(_ vector: EncryptionVectors.KeyCodes.Code) throws {
        #expect(try GraphKey(code: vector.code).bytes.hexString == vectors.keyCodes.key)
    }

    @Test(arguments: vectors.keyCodes.refused)
    func refusesKeyCode(_ vector: EncryptionVectors.KeyCodes.Code) {
        #expect(throws: InvalidKeyCode.self) { try GraphKey(code: vector.code) }
    }
}
