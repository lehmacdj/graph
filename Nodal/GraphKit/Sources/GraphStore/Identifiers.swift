import Foundation

/// Fixed-length random identifiers stored as raw bytes.
public protocol FixedBytesIdentifier: Hashable, Comparable, Sendable,
    CustomStringConvertible
{
    static var byteCount: Int { get }
    var bytes: Data { get }
    init(uncheckedBytes: Data)
}

extension FixedBytesIdentifier {
    public init?(bytes: Data) {
        guard bytes.count == Self.byteCount else { return nil }
        self.init(uncheckedBytes: Data(bytes))
    }

    public init?(hex: String) {
        guard let bytes = Data(hex: hex) else { return nil }
        self.init(bytes: bytes)
    }

    /// Nil also if it isn't spelled as `hex` is.
    public init?(lowercaseHex text: String) {
        self.init(hex: text)
        guard hex.utf8.elementsEqual(text.utf8) else { return nil }
    }

    public static func random() -> Self {
        var generator = SystemRandomNumberGenerator()
        let bytes = (0..<byteCount).map { _ in UInt8.random(in: .min ... .max, using: &generator) }
        return Self(uncheckedBytes: Data(bytes))
    }

    /// Lowercase hexadecimal.
    public var hex: String { bytes.hexString }
    public var description: String { hex }

    /// Lexicographic order of the bytes.
    public static func < (lhs: Self, rhs: Self) -> Bool {
        lhs.bytes.lexicographicallyPrecedes(rhs.bytes)
    }
}

/// 16 random bytes generated for each new database (**permanent**).
public struct DeviceID: FixedBytesIdentifier {
    public static let byteCount = 16
    public let bytes: Data
    public init(uncheckedBytes: Data) { bytes = uncheckedBytes }
}

/// 16 random bytes generated when a graph is created (**permanent**).
public struct GraphID: FixedBytesIdentifier {
    public static let byteCount = 16
    public let bytes: Data
    public init(uncheckedBytes: Data) { bytes = uncheckedBytes }
}

/// Names a change: the start of a hash of its bytes (**permanent**).
public struct ChangeID: FixedBytesIdentifier {
    public static let byteCount = 16
    public let bytes: Data
    public init(uncheckedBytes: Data) { bytes = uncheckedBytes }
}

/// The random bytes of a change, which keep two edits apart that are the same
/// otherwise (**permanent**).
public struct ChangeRandom: FixedBytesIdentifier {
    public static let byteCount = 8
    public let bytes: Data
    public init(uncheckedBytes: Data) { bytes = uncheckedBytes }
}

/// Names what one action created, as a list of tags in a change has it: the
/// action's change, and its index in there.
public enum ActionTag: Hashable, Sendable, Comparable, CustomStringConvertible {
    /// An earlier action of the change that has the list.
    case own(UInt64)
    case other(ChangeID, UInt64)

    /// The order of the encodings (**permanent**).
    public static func < (lhs: ActionTag, rhs: ActionTag) -> Bool {
        switch (lhs, rhs) {
        case (.own(let a), .own(let b)): a < b
        case (.own, .other): true
        case (.other, .own): false
        case (.other(let a, let i), .other(let b, let j)): (a, i) < (b, j)
        }
    }

    public var cbor: CBOR {
        switch self {
        case .own(let index): .unsigned(index)
        case .other(let change, let index): .array([.bytes(change.bytes), .unsigned(index)])
        }
    }

    public var description: String {
        switch self {
        case .own(let index): "\(index)"
        case .other(let change, let index): "\(change.hex)/\(index)"
        }
    }
}

/// Node identifiers (NIDs): 12 base62 characters.
public enum NID {
    public static let origin = "000000000000"
    public static let length = 12
    static let digits = Array(
        "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")

    /// Whether `text` is a NID: exactly 12 characters from `0-9A-Za-z`.
    public static func isValid(_ text: String) -> Bool {
        text.utf8.count == length && text.utf8.allSatisfy { byte in
            (UInt8(ascii: "0")...UInt8(ascii: "9")).contains(byte)
                || (UInt8(ascii: "A")...UInt8(ascii: "Z")).contains(byte)
                || (UInt8(ascii: "a")...UInt8(ascii: "z")).contains(byte)
        }
    }

    public static func random() -> String {
        var generator = SystemRandomNumberGenerator()
        return String((0..<length).map { _ in digits.randomElement(using: &generator)! })
    }
}

// MARK: Hex

extension Data {
    /// Lowercase hexadecimal digits.
    public var hexString: String {
        let digits = Array("0123456789abcdef".utf8)
        var out = [UInt8]()
        out.reserveCapacity(count * 2)
        for byte in self {
            out.append(digits[Int(byte >> 4)])
            out.append(digits[Int(byte & 0xf)])
        }
        return String(decoding: out, as: UTF8.self)
    }

    /// Parses hexadecimal digits (either case); nil unless the whole string is
    /// an even number of hex digits.
    public init?(hex: String) {
        let utf8 = Array(hex.utf8)
        guard utf8.count.isMultiple(of: 2) else { return nil }
        func nibble(_ c: UInt8) -> UInt8? {
            switch c {
            case UInt8(ascii: "0")...UInt8(ascii: "9"): c - UInt8(ascii: "0")
            case UInt8(ascii: "a")...UInt8(ascii: "f"): c - UInt8(ascii: "a") + 10
            case UInt8(ascii: "A")...UInt8(ascii: "F"): c - UInt8(ascii: "A") + 10
            default: nil
            }
        }
        var bytes = [UInt8]()
        bytes.reserveCapacity(utf8.count / 2)
        var i = 0
        while i < utf8.count {
            guard let hi = nibble(utf8[i]), let lo = nibble(utf8[i + 1]) else { return nil }
            bytes.append(hi << 4 | lo)
            i += 2
        }
        self.init(bytes)
    }
}
