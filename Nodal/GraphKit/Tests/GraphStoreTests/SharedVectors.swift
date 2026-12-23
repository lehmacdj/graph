import Foundation
import GraphStore
import Testing

/// The shared test vectors of the CBOR and the clock.
struct SharedVectors: Decodable {
    let maxDrift: UInt64
    let wellFormedCBOR: [CBORVector]
    let invalidCBOR: [CBORVector]
    let hlc: [HLCVector]

    static let url = URL(filePath: #filePath)
        .deletingLastPathComponent()  // GraphStoreTests
        .deletingLastPathComponent()  // Tests
        .deletingLastPathComponent()  // GraphKit
        .deletingLastPathComponent()  // Nodal
        .deletingLastPathComponent()  // repository root
        .appending(path: "docs/storage-sync-vectors/cbor-and-clocks.json")

    static func load() throws -> SharedVectors {
        try JSONDecoder().decode(SharedVectors.self, from: Data(contentsOf: url))
    }
}

struct CBORVector: Decodable, CustomTestStringConvertible {
    let name: String
    let cbor: String

    var testDescription: String { name }
}

struct HLCVector: Decodable, CustomTestStringConvertible {
    let name: String
    let event: String
    let state: [UInt64]
    let now: UInt64
    let remote: [UInt64]?
    let result: Result

    enum Result: Decodable, Equatable {
        case deferred
        case hlc(HLC)

        init(from decoder: any Decoder) throws {
            let c = try decoder.singleValueContainer()
            if let s = try? c.decode(String.self), s == "defer" {
                self = .deferred
            } else {
                let parts = try c.decode([UInt64].self)
                self = .hlc(HLC(wall: parts[0], counter: UInt32(parts[1])))
            }
        }
    }

    var testDescription: String { name }
}
