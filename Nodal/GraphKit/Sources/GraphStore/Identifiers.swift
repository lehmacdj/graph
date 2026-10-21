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

/// 16 random bytes generated once per database copy (**permanent**).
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

/// The BLAKE3 hash of a blob's content, which is its name.
public struct BlobHash: FixedBytesIdentifier {
    public static let byteCount = 32
    public let bytes: Data
    public init(uncheckedBytes: Data) { bytes = uncheckedBytes }

    public init(of content: some DataProtocol) {
        self.init(uncheckedBytes: Data(BLAKE3.hash(content)))
    }
}

/// A blob reference as stored in a set-data action.
public struct BlobRef: Hashable, Sendable {
    public var hash: BlobHash
    public var size: UInt64

    public init(hash: BlobHash, size: UInt64) {
        self.hash = hash
        self.size = size
    }
}

/// A labeled edge `(source, label, sink)`.
///
/// Equality, hashing and order compare the exact code points (UTF-8 bytes)
/// of the three texts, never canonical equivalence: `café` with a combining
/// accent and precomposed `café` are different labels.
public struct GraphEdge: Hashable, Sendable, Comparable, CustomStringConvertible {
    public var source: String
    public var label: String
    public var sink: String

    public init(source: String, label: String, sink: String) {
        self.source = source
        self.label = label
        self.sink = sink
    }

    public static func == (lhs: GraphEdge, rhs: GraphEdge) -> Bool {
        lhs.source.utf8.elementsEqual(rhs.source.utf8)
            && lhs.label.utf8.elementsEqual(rhs.label.utf8)
            && lhs.sink.utf8.elementsEqual(rhs.sink.utf8)
    }

    public func hash(into hasher: inout Hasher) {
        for text in [source, label, sink] {
            hasher.combine(text.utf8.count)
            for byte in text.utf8 { hasher.combine(byte) }
        }
    }

    /// Code point order of source, then label, then sink (UTF-8 byte order
    /// is code point order).
    public static func < (lhs: GraphEdge, rhs: GraphEdge) -> Bool {
        for (l, r) in [(lhs.source, rhs.source), (lhs.label, rhs.label), (lhs.sink, rhs.sink)]
        where !l.utf8.elementsEqual(r.utf8) {
            return l.utf8.lexicographicallyPrecedes(r.utf8)
        }
        return false
    }

    /// Labels are any Unicode text except U+0000.
    public static func isValidLabel(_ label: String) -> Bool {
        !label.utf8.contains(0)
    }

    public var description: String { "\(source) -[\(label)]-> \(sink)" }
}

/// Identifies one add action: `[device, seq, index]`, the index being the
/// action's position in its operation's action array.
public struct ActionTag: Hashable, Sendable, Comparable, CustomStringConvertible {
    public var device: DeviceID
    public var seq: UInt64
    public var index: UInt64

    public init(device: DeviceID, seq: UInt64, index: UInt64) {
        self.device = device
        self.seq = seq
        self.index = index
    }

    public static func < (lhs: ActionTag, rhs: ActionTag) -> Bool {
        (lhs.device, lhs.seq, lhs.index) < (rhs.device, rhs.seq, rhs.index)
    }

    public var description: String { "\(device.hex)/\(seq)/\(index)" }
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
