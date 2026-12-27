import CryptoKit
import Foundation

/// The key code: `gk1-` and 55 characters of Crockford base32 in groups of 5,
/// for the 32 key bytes and the first 2 bytes of their SHA-256 hash.
extension GraphKey {
    private static let alphabet = Array("0123456789abcdefghjkmnpqrstvwxyz".utf8)
    private static let prefix = Array("gk1".utf8)
    private static let checkByteCount = 2
    /// 272 bits in characters of 5 bits; the last has 3 bits to spare.
    private static let characterCount = 55

    private static func check(_ key: Data) -> Data {
        Data(SHA256.hash(data: key).prefix(checkByteCount))
    }

    public var code: String {
        var characters: [UInt8] = []
        var bits: UInt32 = 0
        var bitCount = 0
        for byte in bytes + Self.check(bytes) {
            bits = bits << 8 | UInt32(byte)
            bitCount += 8
            while bitCount >= 5 {
                bitCount -= 5
                characters.append(Self.alphabet[Int(bits >> UInt32(bitCount) & 31)])
            }
        }
        characters.append(Self.alphabet[Int(bits << UInt32(5 - bitCount) & 31)])
        let groups = stride(from: 0, to: characters.count, by: 5).map {
            String(decoding: characters[$0..<$0 + 5], as: UTF8.self)
        }
        return "gk1-" + groups.joined(separator: "-")
    }

    /// Reads a code in either case, ignoring hyphens and every character with
    /// the Unicode property White_Space, and taking `i` and `l` for `1` and `o`
    /// for `0`, also in the prefix. The prefix is required.
    public init(code: String) throws(InvalidKeyCode) {
        var characters: [UInt8] = []
        for scalar in code.unicodeScalars where !scalar.properties.isWhitespace {
            // Only ASCII letters have two cases here.
            guard scalar.isASCII else { throw .character }
            switch scalar {
            case "-": continue
            case "i", "I", "l", "L": characters.append(UInt8(ascii: "1"))
            case "o", "O": characters.append(UInt8(ascii: "0"))
            case "A"..."Z": characters.append(UInt8(scalar.value) | 0x20)
            default: characters.append(UInt8(scalar.value))
            }
        }
        let values = characters.map(Self.alphabet.firstIndex)
        if values.contains(nil) { throw .character }
        guard characters.starts(with: Self.prefix) else { throw .prefix }
        guard characters.count == Self.prefix.count + Self.characterCount else {
            throw .length(characters.count)
        }

        var decoded = Data()
        var bits: UInt32 = 0
        var bitCount = 0
        for value in values.compactMap(\.self).dropFirst(Self.prefix.count) {
            bits = bits << 5 | UInt32(value)
            bitCount += 5
            if bitCount >= 8 {
                bitCount -= 8
                decoded.append(UInt8(truncatingIfNeeded: bits >> UInt32(bitCount)))
            }
        }
        let spareBits = bits & (1 << UInt32(bitCount) - 1)
        let key = Data(decoded.prefix(Self.byteCount))
        guard spareBits == 0, decoded.dropFirst(Self.byteCount) == Self.check(key),
            let result = GraphKey(bytes: key)
        else { throw .check }
        self = result
    }
}

/// Why a text isn't a key code. It doesn't repeat the text or any part of it, since that may
/// be a key with one wrong character.
public enum InvalidKeyCode: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// It has something that is neither in the alphabet nor ignored.
    case character
    case prefix
    /// How many characters it has with the prefix, without what is ignored.
    case length(Int)
    /// The check characters aren't those of the rest.
    case check

    public var description: String {
        let reason = switch self {
        case .character:
            "it has a character that no key code has. A code has only digits, hyphens and the "
                + "letters of the English alphabet without u"
        case .prefix: "it doesn't begin with \"gk1-\""
        case .length(let count):
            "it has \(count) letters and digits, and a code has 58: \"gk1-\" and then 11 groups "
                + "of 5"
        case .check: "it has the right length, but at least one character is mistyped"
        }
        return "This isn't a valid key code: \(reason) (invalid-key-code)"
    }

    public var errorDescription: String? { description }
}
