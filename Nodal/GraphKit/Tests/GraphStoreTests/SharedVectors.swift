import Foundation
import GraphStore
import Testing

/// The shared test vectors of the CBOR and the clock.
struct SharedVectors: Decodable {
    let maxDrift: Int64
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
    let state: [Int64]
    let now: Int64
    let remote: [Int64]?
    let result: Result

    struct Result: Decodable {
        /// Nil for `refused`.
        let time: HLC?

        init(from decoder: any Decoder) throws {
            let c = try decoder.singleValueContainer()
            if let s = try? c.decode(String.self), s == "refused" {
                time = nil
            } else {
                let parts = try c.decode([Int64].self)
                time = HLC(wall: parts[0], counter: UInt32(parts[1]))
            }
        }
    }

    var testDescription: String { name }
}
