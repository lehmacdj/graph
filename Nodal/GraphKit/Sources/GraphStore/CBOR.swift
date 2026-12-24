import Foundation

/// A CBOR (RFC 8949) data item.
///
/// Decoding accepts any well-formed item in the deterministic encoding of
/// RFC 8949 section 4.2.1 (phase 1 of decoding an operation in
/// docs/storage-sync.md at 809106c0): definite lengths, shortest-form arguments and
/// floats, map keys unique and in the bytewise order of their encodings,
/// valid UTF-8, nesting at most `maximumDepth` arrays, maps and tags deep.
/// Encoding produces that encoding, so for every decoded item
/// `encoded()` returns the bytes it was decoded from.
///
/// The storage format itself uses only unsigned integers, byte strings, text
/// strings, arrays, maps with unsigned-integer keys, and `null`; the other
/// cases exist so that values under map keys this version does not know can
/// have any type.
///
/// Equality and hashing compare encodings, so text compares as exact code
/// points (never by canonical equivalence).
public indirect enum CBOR: Hashable, Sendable {
    case unsigned(UInt64)
    /// The negative integer `-1 - n`.
    case negative(UInt64)
    case bytes(Data)
    case text(String)
    case array([CBOR])
    /// A map whose keys are all unsigned integers.
    case map([UInt64: CBOR])
    /// A map with at least one key that is not an unsigned integer, in the
    /// order of the keys' encodings.
    case otherMap([MapEntry])
    case tagged(UInt64, CBOR)
    /// A simple value other than `null`: 20 is false, 21 true, 23 undefined.
    case simple(UInt8)
    /// Floats, as their bit patterns: half, single and double precision.
    case float16(UInt16)
    case float32(UInt32)
    case float64(UInt64)
    case null

    public struct MapEntry: Hashable, Sendable {
        public var key: CBOR
        public var value: CBOR

        public init(key: CBOR, value: CBOR) {
            self.key = key
            self.value = value
        }
    }

    public static func == (lhs: CBOR, rhs: CBOR) -> Bool { lhs.encoded() == rhs.encoded() }

    public func hash(into hasher: inout Hasher) { hasher.combine(encoded()) }

    public static let `false` = CBOR.simple(20)
    public static let `true` = CBOR.simple(21)
    public static let undefined = CBOR.simple(23)

    /// A map with keys of any type; it is `.map` when every key is unsigned.
    public static func anyMap(_ entries: [MapEntry]) -> CBOR {
        var unsigned: [UInt64: CBOR] = [:]
        for entry in entries {
            guard case .unsigned(let key) = entry.key else {
                return .otherMap(entries.sorted {
                    $0.key.encoded().lexicographicallyPrecedes($1.key.encoded())
                })
            }
            unsigned[key] = entry.value
        }
        return .map(unsigned)
    }
}

public struct CBORDecodingError: Error, Equatable, CustomStringConvertible {
    public enum Reason: Equatable, Sendable {
        case truncated
        case trailingBytes
        case indefiniteLength
        case nonShortestArgument
        case nonShortestFloat
        case reservedAdditionalInfo(UInt8)
        case invalidSimpleValue(UInt8)
        case unexpectedBreak
        case mapKeysNotAscending
        case invalidUTF8
        case tooDeep
        case lengthTooLarge
    }

    public let reason: Reason
    /// Byte offset of the data item where decoding failed.
    public let offset: Int

    public var description: String {
        let what = switch reason {
        case .truncated: "the data ends in the middle of a value"
        case .trailingBytes: "there are bytes after the value"
        case .indefiniteLength: "an indefinite-length item"
        case .nonShortestArgument: "an integer or length not in shortest form"
        case .nonShortestFloat: "a float that a shorter float represents exactly"
        case .reservedAdditionalInfo(let info):
            "reserved additional information \(info)"
        case .invalidSimpleValue(let value):
            "a simple value (\(value)) encoded in two bytes that fits in one"
        case .unexpectedBreak: "a break code outside an indefinite-length item"
        case .mapKeysNotAscending:
            "map keys that are duplicated or not in ascending order"
        case .invalidUTF8: "a text string that is not valid UTF-8"
        case .tooDeep:
            "arrays, maps and tags nested more than \(CBOR.maximumDepth) deep"
        case .lengthTooLarge: "a length larger than the data"
        }
        return "Invalid CBOR at byte \(offset): \(what) (\(reason))"
    }
}

// MARK: Encoding

extension CBOR {
    public func encoded() -> Data {
        var out: [UInt8] = []
        encode(into: &out)
        return Data(out)
    }

    public func encode(into out: inout [UInt8]) {
        switch self {
        case .unsigned(let value):
            CBOR.appendHead(major: 0, argument: value, to: &out)
        case .negative(let value):
            CBOR.appendHead(major: 1, argument: value, to: &out)
        case .bytes(let data):
            CBOR.appendHead(major: 2, argument: UInt64(data.count), to: &out)
            out.append(contentsOf: data)
        case .text(let string):
            let utf8 = Array(string.utf8)
            CBOR.appendHead(major: 3, argument: UInt64(utf8.count), to: &out)
            out.append(contentsOf: utf8)
        case .array(let items):
            CBOR.appendHead(major: 4, argument: UInt64(items.count), to: &out)
            for item in items { item.encode(into: &out) }
        case .map(let entries):
            CBOR.appendHead(major: 5, argument: UInt64(entries.count), to: &out)
            // For unsigned keys the bytewise order of encodings is numeric
            // order.
            for key in entries.keys.sorted() {
                CBOR.appendHead(major: 0, argument: key, to: &out)
                entries[key]!.encode(into: &out)
            }
        case .otherMap(let entries):
            CBOR.appendHead(major: 5, argument: UInt64(entries.count), to: &out)
            let encoded = entries.map { ($0.key.encoded(), $0.value) }
                .sorted { $0.0.lexicographicallyPrecedes($1.0) }
            for (key, value) in encoded {
                out.append(contentsOf: key)
                value.encode(into: &out)
            }
        case .tagged(let tag, let item):
            CBOR.appendHead(major: 6, argument: tag, to: &out)
            item.encode(into: &out)
        case .simple(let value):
            if value < 24 {
                out.append(0xe0 | value)
            } else {
                out.append(0xf8)
                out.append(value)
            }
        case .float16(let bits):
            out.append(0xf9)
            CBOR.appendBigEndian(UInt64(bits), bytes: 2, to: &out)
        case .float32(let bits):
            out.append(0xfa)
            CBOR.appendBigEndian(UInt64(bits), bytes: 4, to: &out)
        case .float64(let bits):
            out.append(0xfb)
            CBOR.appendBigEndian(bits, bytes: 8, to: &out)
        case .null:
            out.append(0xf6)
        }
    }

    public static func appendHead(major: UInt8, argument: UInt64, to out: inout [UInt8]) {
        let m = major << 5
        switch argument {
        case 0..<24:
            out.append(m | UInt8(argument))
        case 24...0xff:
            out.append(m | 24)
            out.append(UInt8(argument))
        case 0x100...0xffff:
            out.append(m | 25)
            appendBigEndian(argument, bytes: 2, to: &out)
        case 0x1_0000...0xffff_ffff:
            out.append(m | 26)
            appendBigEndian(argument, bytes: 4, to: &out)
        default:
            out.append(m | 27)
            appendBigEndian(argument, bytes: 8, to: &out)
        }
    }

    private static func appendBigEndian(
        _ value: UInt64, bytes: Int, to out: inout [UInt8]
    ) {
        for i in stride(from: bytes - 1, through: 0, by: -1) {
            out.append(UInt8(truncatingIfNeeded: value >> (8 * UInt64(i))))
        }
    }
}

// MARK: Decoding

extension CBOR {
    /// How deep arrays, maps and tags may nest (docs/storage-sync.md at 809106c0,
    /// Encoding): an array inside an array is two levels; scalars add none.
    /// Operations nest five levels deep.
    public static let maximumDepth = 16

    public static func decode(_ data: Data) throws(CBORDecodingError) -> CBOR {
        let bytes = [UInt8](data)
        var decoder = Decoder(bytes: bytes)
        let value = try decoder.decodeItem(depth: 0)
        guard decoder.position == bytes.count else {
            throw CBORDecodingError(reason: .trailingBytes, offset: decoder.position)
        }
        return value
    }

    /// Decodes the item at `position` in the bytes and moves `position` past
    /// it; `depth` is the number of arrays, maps and tags that contain it.
    /// `position` doesn't move if this throws.
    public static func decodeItem(
        in bytes: [UInt8], at position: inout Int, depth: Int
    ) throws(CBORDecodingError) -> CBOR {
        var decoder = Decoder(bytes: bytes, position: position)
        let value = try decoder.decodeItem(depth: depth)
        position = decoder.position
        return value
    }

    /// Reads only the head of the item at `position`: its major type (not 7)
    /// and its argument, such as the number of an array's elements.
    public static func decodeHead(
        in bytes: [UInt8], at position: inout Int
    ) throws(CBORDecodingError) -> (major: UInt8, argument: UInt64) {
        var decoder = Decoder(bytes: bytes, position: position)
        let initial = try decoder.byte()
        let argument = try decoder.readArgument(info: initial & 0x1f, itemStart: position)
        position = decoder.position
        return (initial >> 5, argument)
    }

    private struct Decoder {
        let bytes: [UInt8]
        var position = 0

        /// Decodes the item at `position`; `depth` is the number of arrays,
        /// maps and tags that contain it.
        mutating func decodeItem(depth: Int) throws(CBORDecodingError) -> CBOR {
            let start = position
            let initial = try byte()
            let major = initial >> 5
            let info = initial & 0x1f
            if major == 7 { return try decodeSimpleOrFloat(info: info, itemStart: start) }
            if major >= 4 && depth >= CBOR.maximumDepth {
                throw CBORDecodingError(reason: .tooDeep, offset: start)
            }
            let argument = try readArgument(info: info, itemStart: start)
            switch major {
            case 0:
                return .unsigned(argument)
            case 1:
                return .negative(argument)
            case 2:
                return .bytes(Data(try take(argument, itemStart: start)))
            case 3:
                let utf8 = try take(argument, itemStart: start)
                guard let string = String(validating: utf8, as: UTF8.self) else {
                    throw CBORDecodingError(reason: .invalidUTF8, offset: start)
                }
                return .text(string)
            case 4:
                // Every item takes at least one byte.
                guard argument <= UInt64(bytes.count - position) else {
                    throw CBORDecodingError(reason: .lengthTooLarge, offset: start)
                }
                var items: [CBOR] = []
                items.reserveCapacity(Int(argument))
                for _ in 0..<argument {
                    items.append(try decodeItem(depth: depth + 1))
                }
                return .array(items)
            case 5:
                guard argument <= UInt64(bytes.count - position) / 2 else {
                    throw CBORDecodingError(reason: .lengthTooLarge, offset: start)
                }
                var entries: [MapEntry] = []
                entries.reserveCapacity(Int(argument))
                var previousKey: ArraySlice<UInt8>?
                for _ in 0..<argument {
                    let keyStart = position
                    let key = try decodeItem(depth: depth + 1)
                    let keyBytes = bytes[keyStart..<position]
                    if let previousKey, !previousKey.lexicographicallyPrecedes(keyBytes) {
                        throw CBORDecodingError(reason: .mapKeysNotAscending, offset: keyStart)
                    }
                    previousKey = keyBytes
                    entries.append(MapEntry(key: key, value: try decodeItem(depth: depth + 1)))
                }
                return .anyMap(entries)
            default:
                return .tagged(argument, try decodeItem(depth: depth + 1))
            }
        }

        mutating func decodeSimpleOrFloat(
            info: UInt8, itemStart: Int
        ) throws(CBORDecodingError) -> CBOR {
            switch info {
            case 22:
                return .null
            case 0..<24:
                return .simple(info)
            case 24:
                let value = try byte()
                guard value >= 32 else {
                    throw CBORDecodingError(reason: .invalidSimpleValue(value), offset: itemStart)
                }
                return .simple(value)
            case 25:
                return .float16(UInt16(try readBigEndian(2)))
            case 26:
                let bits = UInt32(try readBigEndian(4))
                guard !CBOR.fitsInHalf(bits) else {
                    throw CBORDecodingError(reason: .nonShortestFloat, offset: itemStart)
                }
                return .float32(bits)
            case 27:
                let bits = try readBigEndian(8)
                guard !CBOR.fitsInSingle(bits) else {
                    throw CBORDecodingError(reason: .nonShortestFloat, offset: itemStart)
                }
                return .float64(bits)
            case 31:
                throw CBORDecodingError(reason: .unexpectedBreak, offset: itemStart)
            default:
                throw CBORDecodingError(reason: .reservedAdditionalInfo(info), offset: itemStart)
            }
        }

        mutating func byte() throws(CBORDecodingError) -> UInt8 {
            guard position < bytes.count else {
                throw CBORDecodingError(reason: .truncated, offset: position)
            }
            defer { position += 1 }
            return bytes[position]
        }

        mutating func readBigEndian(_ count: Int) throws(CBORDecodingError) -> UInt64 {
            var value: UInt64 = 0
            for _ in 0..<count {
                value = value << 8 | UInt64(try byte())
            }
            return value
        }

        mutating func readArgument(
            info: UInt8, itemStart: Int
        ) throws(CBORDecodingError) -> UInt64 {
            let count: Int
            switch info {
            case 0..<24: return UInt64(info)
            case 24: count = 1
            case 25: count = 2
            case 26: count = 4
            case 27: count = 8
            case 31:
                throw CBORDecodingError(reason: .indefiniteLength, offset: itemStart)
            default:
                throw CBORDecodingError(
                    reason: .reservedAdditionalInfo(info), offset: itemStart)
            }
            let value = try readBigEndian(count)
            let minimum: UInt64 = switch count {
            case 1: 24
            case 2: 0x100
            case 4: 0x1_0000
            default: 0x1_0000_0000
            }
            guard value >= minimum else {
                throw CBORDecodingError(reason: .nonShortestArgument, offset: itemStart)
            }
            return value
        }

        mutating func take(
            _ count: UInt64, itemStart: Int
        ) throws(CBORDecodingError) -> ArraySlice<UInt8> {
            guard count <= UInt64(bytes.count - position) else {
                throw CBORDecodingError(reason: .truncated, offset: itemStart)
            }
            let end = position + Int(count)
            defer { position = end }
            return bytes[position..<end]
        }
    }

    /// Whether a single-precision float has the same value (and, for NaN,
    /// payload) as a half-precision one, so that its deterministic encoding
    /// is the half.
    static func fitsInHalf(_ bits: UInt32) -> Bool {
        let exponent = Int((bits >> 23) & 0xff)
        let mantissa = bits & 0x7f_ffff
        if exponent == 0xff {
            // Infinities, and NaNs whose payload fits in 10 bits.
            return mantissa & 0x1fff == 0
        }
        if exponent == 0 { return mantissa == 0 }  // zeros; subnormals are too small
        let e = exponent - 127
        if e > 15 { return false }
        if e >= -14 { return mantissa & 0x1fff == 0 }  // a normal half
        // A subnormal half: a multiple of 2^-24 below 2^-14.
        if e < -24 { return false }
        let significand = UInt32(1 << 23) | mantissa
        let shift = UInt32(-(e + 1))  // 14...23
        return significand & ((1 << shift) - 1) == 0
    }

    /// Whether a double has the same value (and, for NaN, payload) as a
    /// single-precision float.
    static func fitsInSingle(_ bits: UInt64) -> Bool {
        let exponent = Int((bits >> 52) & 0x7ff)
        let mantissa = bits & 0xf_ffff_ffff_ffff
        if exponent == 0x7ff { return mantissa & 0x1fff_ffff == 0 }
        if exponent == 0 { return mantissa == 0 }
        let e = exponent - 1023
        if e > 127 { return false }
        if e >= -126 { return mantissa & 0x1fff_ffff == 0 }
        // A subnormal single: a multiple of 2^-149 below 2^-126. The value is
        // significand · 2^(e − 52), so the significand's low −97 − e bits
        // (30...52) must be zero.
        if e < -149 { return false }
        let significand = (UInt64(1) << 52) | mantissa
        let zeroBits = UInt64(-97 - e)
        return significand & ((1 << zeroBits) - 1) == 0
    }
}

// MARK: Accessors

extension CBOR {
    public var unsignedValue: UInt64? {
        if case .unsigned(let v) = self { v } else { nil }
    }
    /// An unsigned integer below 2^63, as every one of the format is, so that
    /// it fits SQLite's signed 64-bit integers.
    public var naturalValue: UInt64? {
        unsignedValue.flatMap { Int64(exactly: $0) == nil ? nil : $0 }
    }
    public static func integer(_ value: Int64) -> CBOR {
        value < 0 ? .negative(UInt64(~value)) : .unsigned(UInt64(value))
    }
    /// An integer from -2^63 to 2^63 - 1.
    public var int64Value: Int64? {
        switch self {
        case .unsigned(let n): Int64(exactly: n)
        case .negative(let n): Int64(exactly: n).map { ~$0 }  // -1 - n
        default: nil
        }
    }
    public var bytesValue: Data? {
        if case .bytes(let v) = self { v } else { nil }
    }
    public var textValue: String? {
        if case .text(let v) = self { v } else { nil }
    }
    public var arrayValue: [CBOR]? {
        if case .array(let v) = self { v } else { nil }
    }
    /// The value under an unsigned key of a map (of either kind).
    public func entry(_ key: UInt64) -> CBOR? {
        switch self {
        case .map(let fields): fields[key]
        case .otherMap(let entries): entries.first { $0.key == .unsigned(key) }?.value
        default: nil
        }
    }

    /// The map with the value under an unsigned key that it has replaced;
    /// any other value is returned unchanged.
    public func setting(_ key: UInt64, _ value: CBOR) -> CBOR {
        switch self {
        case .map(var fields):
            if fields[key] != nil { fields[key] = value }
            return .map(fields)
        case .otherMap(var entries):
            if let i = entries.firstIndex(where: { $0.key == .unsigned(key) }) {
                entries[i].value = value
            }
            return .otherMap(entries)
        default:
            return self
        }
    }

    public var isNull: Bool {
        if case .null = self { true } else { false }
    }
}
