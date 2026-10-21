import Foundation
import GraphStore
import Testing

@Suite struct BLAKE3Tests {
    struct OfficialVectors: Decodable {
        struct Case: Decodable {
            let input_len: Int
            let hash: String
        }
        let cases: [Case]
    }

    static func input(length: Int) -> [UInt8] {
        (0..<length).map { UInt8($0 % 251) }
    }

    @Test func officialTestVectors() throws {
        let url = try #require(Bundle.module.url(
            forResource: "blake3_test_vectors", withExtension: "json",
            subdirectory: "Resources"))
        let vectors = try JSONDecoder().decode(OfficialVectors.self, from: Data(contentsOf: url))
        #expect(vectors.cases.count > 30)
        for c in vectors.cases {
            let input = Self.input(length: c.input_len)
            let expected = try #require(Data(hex: c.hash))
            // Extended output, and the default length is its prefix.
            #expect(Data(BLAKE3.hash(input, length: expected.count)) == expected,
                    "input length \(c.input_len)")
            #expect(Data(BLAKE3.hash(input)) == expected.prefix(32))
            // Incremental updates in uneven pieces give the same hash.
            var hasher = BLAKE3()
            var rest = input[...]
            var piece = 1
            while !rest.isEmpty {
                hasher.update(Data(rest.prefix(piece)))
                rest = rest.dropFirst(piece)
                piece = piece * 3 + 1
            }
            #expect(Data(hasher.finalize()) == expected.prefix(32))
        }
    }
}

@Suite struct CBORTests {
    @Test func encodesShortestForms() throws {
        let cases: [(CBOR, String)] = [
            (.unsigned(0), "00"), (.unsigned(23), "17"), (.unsigned(24), "1818"),
            (.unsigned(255), "18ff"), (.unsigned(256), "190100"),
            (.unsigned(65535), "19ffff"), (.unsigned(65536), "1a00010000"),
            (.unsigned(UInt64(UInt32.max)), "1affffffff"),
            (.unsigned(UInt64(UInt32.max) + 1), "1b0000000100000000"),
            (.unsigned(.max), "1bffffffffffffffff"),
            (.bytes(Data()), "40"), (.bytes(Data([1, 2])), "420102"),
            (.text(""), "60"), (.text("a"), "6161"), (.text("ü"), "62c3bc"),
            (.array([]), "80"), (.array([.null, .unsigned(1)]), "82f601"),
            (.map([:]), "a0"), (.null, "f6"),
            // Keys in ascending numeric order regardless of insertion.
            (.map([1000: .null, 24: .null, 0: .null, 23: .null]), "a400f617f61818f61903e8f6"),
        ]
        for (value, hex) in cases {
            #expect(value.encoded().hexString == hex)
            #expect(try CBOR.decode(Data(hex: hex)!) == value)
        }
    }

    @Test func roundTripsRandomValues() throws {
        var rng = SplitMix64(seed: 0xC0FFEE)
        for _ in 0..<2000 {
            let value = randomCBOR(&rng, depth: 0)
            let bytes = value.encoded()
            let decoded = try CBOR.decode(bytes)
            #expect(decoded == value)
            #expect(decoded.encoded() == bytes)
        }
    }

    @Test func nestingLimit() throws {
        var value = CBOR.null
        for _ in 0..<CBOR.maximumDepth { value = .array([value]) }
        #expect(try CBOR.decode(value.encoded()) == value)
        for deeper in [CBOR.array([value]), .map([0: value]), .tagged(1, value)] {
            #expect(throws: CBORDecodingError.self) { try CBOR.decode(deeper.encoded()) }
        }
        // Map keys count as nested items too.
        let keyed = CBOR.anyMap([.init(key: value, value: .null)])
        #expect(throws: CBORDecodingError.self) { try CBOR.decode(keyed.encoded()) }
    }

    @Test func floatsMustBeShortest() throws {
        // Values a shorter float represents exactly, including a subnormal
        // half and a NaN whose payload fits.
        for hex in ["fa3f800000", "fa33800000", "fa7fc00000", "fa7f800000",
                    "fb3ff8000000000000", "fb7ff8000000000000", "fb36a0000000000000"] {
            #expect(throws: CBORDecodingError.self, "\(hex)") {
                try CBOR.decode(Data(hex: hex)!)
            }
        }
        // Values that need the width they have.
        for hex in ["fa3f800001", "fa33c00000", "fa7fc00001", "fb3ff0000000000001",
                    "fb36a8000000000000", "fb7ff0000000000001", "f97e00"] {
            let bytes = Data(hex: hex)!
            #expect(try CBOR.decode(bytes).encoded() == bytes, "\(hex)")
        }
    }

    @Test func rejectsHugeLengths() {
        // An array claiming 2^32 elements in a 9-byte input.
        #expect(throws: CBORDecodingError.self) {
            try CBOR.decode(Data(hex: "9b0000000100000000")!)
        }
        #expect(throws: CBORDecodingError.self) {
            try CBOR.decode(Data(hex: "5bffffffffffffffff00")!)
        }
    }

    func randomCBOR(_ rng: inout SplitMix64, depth: Int) -> CBOR {
        let choice = depth > 3 ? rng.next() % 4 : rng.next() % 6
        switch choice {
        case 0:
            let width = rng.next() % 5
            return .unsigned(width == 4 ? rng.next() : rng.next() % (1 << (width * 8 + 4)))
        case 1:
            return .bytes(Data((0..<rng.next() % 40).map { _ in UInt8(truncatingIfNeeded: rng.next()) }))
        case 2:
            let scalars = ["a", "é", "→", "😀", "z", " "]
            return .text((0..<rng.next() % 30).map { _ in scalars[Int(rng.next() % 6)] }.joined())
        case 3:
            return .null
        case 4:
            return .array((0..<rng.next() % 5).map { _ in randomCBOR(&rng, depth: depth + 1) })
        default:
            var map: [UInt64: CBOR] = [:]
            for _ in 0..<rng.next() % 5 {
                map[rng.next() % 300] = randomCBOR(&rng, depth: depth + 1)
            }
            return .map(map)
        }
    }
}

@Suite struct SharedVectorTests {
    static let vectors = try! SharedVectors.load()

    @Test(arguments: vectors.operations)
    func operationEncoding(vector: OperationVector) throws {
        let expected = try #require(Data(hex: vector.cbor))
        #expect(vector.operation.cbor.encoded().hexString == vector.cbor)
        if vector.operation.extra == nil
            && vector.operation.actions.allSatisfy({ $0.extra == nil })
        {
            // Operations without unknown keys encode through GraphOperation alone.
            #expect(vector.operation.operation.encoded() == expected)
        }
        let decoded = try GraphOperation.decode(expected)
        #expect(decoded == .v1(vector.operation.operation, fullyDecoded: vector.fullyDecoded))
    }

    @Test(arguments: vectors.unknownVersionOperations)
    func unknownVersion(vector: UnknownVersionVector) throws {
        let decoded = try GraphOperation.decode(Data(hex: vector.cbor)!)
        #expect(decoded == .unknownVersion(
            vector.version,
            OperationID(device: DeviceID(hex: vector.device)!, seq: vector.seq)))
    }

    @Test(arguments: vectors.wellFormedCBOR)
    func wellFormedCBOR(vector: InvalidVector) throws {
        let bytes = try #require(Data(hex: vector.cbor))
        #expect(try CBOR.decode(bytes).encoded() == bytes)
        let error = #expect(throws: OperationDecodingError.self) {
            try GraphOperation.decode(bytes)
        }
        #expect(error?.id == nil)
    }

    @Test(arguments: vectors.invalidCBOR)
    func invalidCBOR(vector: InvalidVector) throws {
        #expect(throws: CBORDecodingError.self) {
            try CBOR.decode(Data(hex: vector.cbor)!)
        }
        #expect(throws: OperationDecodingError.self) {
            try GraphOperation.decode(Data(hex: vector.cbor)!)
        }
    }

    @Test(arguments: vectors.invalidOperations)
    func invalidOperation(vector: InvalidOperationVector) throws {
        let bytes = try #require(Data(hex: vector.cbor))
        _ = try CBOR.decode(bytes)  // well-formed CBOR
        let error = #expect(throws: OperationDecodingError.self) {
            try GraphOperation.decode(bytes)
        }
        #expect(error?.id == vector.operationID)
    }

    @Test func blobs() throws {
        for blob in Self.vectors.blobs {
            let hash = BlobHash(of: Data(hex: blob.content)!)
            #expect(hash.hex == blob.hash)
            #expect(BlobStore.relativePath(for: hash) == blob.path)
        }
    }

    @Test(arguments: vectors.hlc)
    func hlc(vector: HLCVector) {
        #expect(Self.vectors.maxDrift == HLC.maxDrift)
        let state = HLC(wall: vector.state[0], counter: UInt32(vector.state[1]))
        let result: HLCVector.Result
        if vector.event == "local" {
            result = .hlc(state.localEvent(now: vector.now))
        } else {
            let remote = HLC(wall: vector.remote![0], counter: UInt32(vector.remote![1]))
            result = state.receiving(remote, now: vector.now).map { .hlc($0) } ?? .deferred
        }
        #expect(result == vector.result)
    }
}

/// A small deterministic generator for reproducible randomized tests.
struct SplitMix64: RandomNumberGenerator {
    var state: UInt64

    init(seed: UInt64) { state = seed }

    mutating func next() -> UInt64 {
        state &+= 0x9E37_79B9_7F4A_7C15
        var z = state
        z = (z ^ (z >> 30)) &* 0xBF58_476D_1CE4_E5B9
        z = (z ^ (z >> 27)) &* 0x94D0_49BB_1331_11EB
        return z ^ (z >> 31)
    }
}
