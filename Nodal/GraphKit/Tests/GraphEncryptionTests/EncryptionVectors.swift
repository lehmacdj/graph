import Foundation
import GraphStore
import Testing
import VectorBytes
@testable import GraphEncryption

/// docs/storage-sync-vectors/encryption.json; its README describes the fields.
struct EncryptionVectors: Decodable {
    struct Graph: Decodable {
        let id, key, keyId, encryptionKey, nameKey: String

        var keys: GraphKeys {
            GraphKeys(graph: GraphID(hex: id)!, key: GraphKey(bytes: Data(hex: key)!)!)
        }
    }
    struct Names: Decodable {
        struct ContentTag: Decodable {
            let kind: UInt8
            let content, tag: String
        }
        struct BlobTag: Decodable {
            let hash, tag: String
        }
        struct SegmentName: Decodable, CustomTestStringConvertible {
            let name, outcome, objectName: String
            let device, tagPrefix: String?
            let first, last: UInt64?

            var testDescription: String { name }
        }
        let contentTags: [ContentTag]
        let segmentNames: [SegmentName]
        let blobTags: [BlobTag]
    }
    struct Envelope: Decodable, CustomTestStringConvertible {
        let name: String
        let kind: UInt8
        let salt: String
        let content: VectorContent
        let objectName: String
        let length: Int
        let sha256: String
        let envelope: String?

        var testDescription: String { name }

        func sealed(with keys: GraphKeys) throws -> Data {
            try keys.seal(
                content.bytes(), as: #require(ObjectName(path: objectName)),
                salt: #require(Data(hex: salt)))
        }
    }
    struct Refused: Decodable, CustomTestStringConvertible {
        struct Piece: Decodable {
            let hex: String?
            let from: String?
            let offset: Int?
            let length: Int?
            let sealed: VectorEnvelope?
        }
        let name: String
        let outcome: String
        let step: Int?
        let objectName: String
        let pieces: [Piece]

        var testDescription: String { name }

        func object() throws -> Data {
            var object = Data()
            for piece in pieces {
                if let hex = piece.hex {
                    object += try #require(Data(hex: hex))
                } else if let given = piece.sealed {
                    let sealed = try vectors.graph.keys.seal(
                        given.content.bytes(), as: #require(ObjectName(path: objectName)),
                        salt: #require(Data(hex: given.salt)))
                    #expect(sealed.count == given.length)
                    #expect(ContentHash(of: sealed).hex == given.sha256)
                    object += sealed
                } else {
                    let from = try #require(vectors.envelopes.first { $0.name == piece.from })
                    let start = try #require(piece.offset)
                    let end = start + (try #require(piece.length))
                    object += try from.sealed(with: vectors.graph.keys)[start..<end]
                }
            }
            return object
        }
    }
    struct KeyCodes: Decodable {
        struct Code: Decodable, CustomTestStringConvertible {
            let name, code: String
            var testDescription: String { name }
        }
        let key, code: String
        let accepted, refused: [Code]
    }

    let graph: Graph
    let otherGraphs: [Graph]
    let padme: [[UInt64]]
    let names: Names
    let envelopes: [Envelope]
    let refused: [Refused]
    let keyCodes: KeyCodes
}

let vectors: EncryptionVectors = {
    let url = URL(filePath: #filePath)
        .deletingLastPathComponent()  // GraphEncryptionTests
        .deletingLastPathComponent()  // Tests
        .deletingLastPathComponent()  // GraphKit
        .deletingLastPathComponent()  // Nodal
        .deletingLastPathComponent()  // repository root
        .appending(path: "docs/storage-sync-vectors/encryption.json")
    return try! JSONDecoder().decode(EncryptionVectors.self, from: Data(contentsOf: url))
}()

/// Opens an object that arrives in pieces of the given length.
func open(
    _ object: Data, as name: ObjectName, keys: GraphKeys, pieceLength: Int
) throws -> Data {
    var opener = try EnvelopeOpener(name: name, length: object.count, keys: keys)
    var content = Data()
    var rest = object
    while !rest.isEmpty {
        content += try opener.open(rest.prefix(pieceLength))
        rest = rest.dropFirst(pieceLength)
    }
    try opener.finish()
    return content
}
