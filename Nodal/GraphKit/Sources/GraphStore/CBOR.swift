import Foundation

/// The subset of CBOR (RFC 8949) that the storage format uses: unsigned
/// integers, byte strings, text strings, arrays, maps with unsigned-integer
/// keys, and `null`.
///
/// Encoding is deterministic (RFC 8949 section 4.2.1): shortest-form
/// arguments, definite lengths, map keys in ascending order (for unsigned keys
/// the bytewise order of their encodings is numeric order).
///
/// Decoding is strict: it accepts exactly the encodings this encoder produces,
/// so two implementations that disagree surface the disagreement as an error
/// rather than as different bytes for the same value.
public indirect enum CBOR: Hashable, Sendable {
    case unsigned(UInt64)
    case bytes(Data)
    case text(String)
    case array([CBOR])
    case map([UInt64: CBOR])
    case null
}

public struct CBORDecodingError: Error, Equatable, CustomStringConvertible {
    public enum Reason: Equatable, Sendable {
        case truncated
        case trailingBytes
        case unsupportedType(majorType: UInt8, additionalInfo: UInt8)
        case indefiniteLength
        case nonShortestArgument
        case reservedAdditionalInfo(UInt8)
        case nonUnsignedMapKey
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
        case .unsupportedType(let major, let info):
            "a CBOR type outside the supported subset (major type \(major), "
                + "additional info \(info))"
        case .indefiniteLength: "an indefinite-length item"
        case .nonShortestArgument: "an integer or length not in shortest form"
        case .reservedAdditionalInfo(let info):
            "reserved additional information \(info)"
        case .nonUnsignedMapKey: "a map key that is not an unsigned integer"
        case .mapKeysNotAscending:
            "map keys that are duplicated or not in ascending order"
        case .invalidUTF8: "a text string that is not valid UTF-8"
        case .tooDeep: "nesting deeper than the decoder allows"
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
            for key in entries.keys.sorted() {
                CBOR.appendHead(major: 0, argument: key, to: &out)
                entries[key]!.encode(into: &out)
            }
        case .null:
            out.append(0xf6)
        }
    }

    static func appendHead(major: UInt8, argument: UInt64, to out: inout [UInt8]) {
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
    /// Nesting limit; operations nest four levels deep.
    public static let maximumDepth = 32

    public static func decode(_ data: Data) throws(CBORDecodingError) -> CBOR {
        let bytes = [UInt8](data)
        var decoder = Decoder(bytes: bytes)
        let value = try decoder.decodeItem(depth: 0)
        guard decoder.position == bytes.count else {
            throw CBORDecodingError(reason: .trailingBytes, offset: decoder.position)
        }
        return value
    }

    private struct Decoder {
        let bytes: [UInt8]
        var position = 0

        mutating func decodeItem(depth: Int) throws(CBORDecodingError) -> CBOR {
            let start = position
            guard depth < CBOR.maximumDepth else {
                throw CBORDecodingError(reason: .tooDeep, offset: start)
            }
            let initial = try byte()
            let major = initial >> 5
            let info = initial & 0x1f
            if major == 7 {
                guard info == 22 else {
                    throw CBORDecodingError(
                        reason: .unsupportedType(majorType: major, additionalInfo: info),
                        offset: start)
                }
                return .null
            }
            guard major == 0 || (2...5).contains(major) else {
                throw CBORDecodingError(
                    reason: .unsupportedType(majorType: major, additionalInfo: info),
                    offset: start)
            }
            let argument = try readArgument(info: info, itemStart: start)
            switch major {
            case 0:
                return .unsigned(argument)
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
            default:
                guard argument <= UInt64(bytes.count - position) / 2 else {
                    throw CBORDecodingError(reason: .lengthTooLarge, offset: start)
                }
                var entries: [UInt64: CBOR] = [:]
                var previous: UInt64?
                for _ in 0..<argument {
                    let keyStart = position
                    guard case .unsigned(let key) = try decodeItem(depth: depth + 1)
                    else {
                        throw CBORDecodingError(reason: .nonUnsignedMapKey, offset: keyStart)
                    }
                    if let previous, key <= previous {
                        throw CBORDecodingError(
                            reason: .mapKeysNotAscending, offset: keyStart)
                    }
                    previous = key
                    entries[key] = try decodeItem(depth: depth + 1)
                }
                return .map(entries)
            }
        }

        mutating func byte() throws(CBORDecodingError) -> UInt8 {
            guard position < bytes.count else {
                throw CBORDecodingError(reason: .truncated, offset: position)
            }
            defer { position += 1 }
            return bytes[position]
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
            var value: UInt64 = 0
            for _ in 0..<count {
                value = value << 8 | UInt64(try byte())
            }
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
}

// MARK: Accessors

extension CBOR {
    public var unsignedValue: UInt64? {
        if case .unsigned(let v) = self { v } else { nil }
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
    public var mapValue: [UInt64: CBOR]? {
        if case .map(let v) = self { v } else { nil }
    }
    public var isNull: Bool {
        if case .null = self { true } else { false }
    }
}
