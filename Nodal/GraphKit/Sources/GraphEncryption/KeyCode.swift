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

    /// Reads a code in either case, ignoring spaces, tabs, line breaks and
    /// hyphens, and taking `i` and `l` for `1` and `o` for `0`, also in the
    /// prefix. The prefix is required.
    public init(code: String) throws(InvalidKeyCode) {
        var characters: [UInt8] = []
        for byte in code.utf8 {
            switch byte {
            case UInt8(ascii: " "), UInt8(ascii: "-"), UInt8(ascii: "\t"), UInt8(ascii: "\n"),
                UInt8(ascii: "\r"):
                continue
            case UInt8(ascii: "i"), UInt8(ascii: "I"), UInt8(ascii: "l"), UInt8(ascii: "L"):
                characters.append(UInt8(ascii: "1"))
            case UInt8(ascii: "o"), UInt8(ascii: "O"): characters.append(UInt8(ascii: "0"))
            case UInt8(ascii: "A")...UInt8(ascii: "Z"): characters.append(byte | 0x20)
            default: characters.append(byte)
            }
        }
        guard characters.starts(with: Self.prefix),
            characters.count == Self.prefix.count + Self.characterCount
        else { throw InvalidKeyCode() }

        var decoded = Data()
        var bits: UInt32 = 0
        var bitCount = 0
        for character in characters.dropFirst(Self.prefix.count) {
            guard let value = Self.alphabet.firstIndex(of: character) else {
                throw InvalidKeyCode()
            }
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
        else { throw InvalidKeyCode() }
        self = result
    }
}

/// Text that isn't a key code. It doesn't repeat the text, which may be a
/// key with one wrong character.
public struct InvalidKeyCode: Error, Equatable, CustomStringConvertible {
    public var description: String {
        "This isn't a valid key code: a character is missing or mistyped. A code is "
            + "\"gk1-\" followed by 11 groups of 5 letters and digits (invalid-key-code)"
    }
}
