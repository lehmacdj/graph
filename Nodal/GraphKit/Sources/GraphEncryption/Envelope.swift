import CryptoKit
import Foundation
import GraphStore

/// The layout of an envelope (docs/storage-sync-next/encryption.md,
/// Envelope): a header, then the framed plaintext in sealed chunks. The framed
/// plaintext is the content's length, the content, and zeros.
enum Envelope {
    static let version: UInt8 = 1
    static let saltLength = 32
    static let chunkLength = 65_536
    static let authenticationTagLength = 16
    static let sealedChunkLength = chunkLength + authenticationTagLength
    /// The content's length before the content.
    static let frameLength = 8
    static let minimumLength =
        EnvelopeHeader.length + frameLength + authenticationTagLength

    /// The length that `n` bytes are padded to, for `n` from 2 to 2^63 + 7.
    static func padme(_ n: UInt64) -> UInt64 {
        let e = UInt64(63 - n.leadingZeroBitCount)
        let s = UInt64(64 - e.leadingZeroBitCount)
        let unit = UInt64(1) << (e - s)
        return (n + unit - 1) & ~(unit - 1)
    }

    static func chunkCount(paddedLength: Int) -> Int {
        (paddedLength - 1) / chunkLength + 1
    }

    static func nonce(chunk: Int, isLast: Bool) -> ChaChaPoly.Nonce {
        let bytes = Data(count: 3) + bigEndian(UInt64(chunk)) + [isLast ? 1 : 0]
        return try! ChaChaPoly.Nonce(data: bytes)  // always 12 bytes
    }

    static func bigEndian(_ value: UInt64) -> Data {
        withUnsafeBytes(of: value.bigEndian) { Data($0) }
    }
}

/// The first 53 bytes of an envelope. They aren't secret, but every chunk
/// authenticates them, together with the object's name.
public struct EnvelopeHeader: Sendable, Equatable {
    public static let length = 53
    /// The length of the shortest envelope, with its header.
    public static let shortestObject = Envelope.minimumLength
    /// The length of the envelope of content with this length.
    public static func objectLength(forContentOf length: Int) -> Int {
        let padded = Int(Envelope.padme(UInt64(length) + UInt64(Envelope.frameLength)))
        return self.length + padded
            + Envelope.chunkCount(paddedLength: padded) * Envelope.authenticationTagLength
    }
    static let magic = Data("gso".utf8)

    public let kind: ObjectKind
    /// The key that sealed the envelope. A device that doesn't know yet which
    /// key its graph uses reads it here, and then opens the object with it.
    public let keyID: KeyID
    let salt: Data

    init(kind: ObjectKind, keyID: KeyID, salt: Data) {
        self.kind = kind
        self.keyID = keyID
        self.salt = salt
    }

    /// Reads the header at the start of an object whose name implies `kind`.
    public init(of object: Data, expecting kind: ObjectKind) throws(JunkObject) {
        guard object.count >= Self.length else { throw .tooShort(length: object.count) }
        let bytes = Data(object.prefix(Self.length))
        guard bytes.starts(with: Self.magic) else { throw .wrongMagic }
        guard bytes[3] == Envelope.version else { throw .unknownVersion(bytes[3]) }
        guard bytes[4] == kind.rawValue else {
            throw .wrongKind(found: bytes[4], expected: kind)
        }
        self.init(
            kind: kind, keyID: KeyID(uncheckedBytes: Data(bytes[5..<21])),
            salt: Data(bytes[21...]))
    }

    var bytes: Data {
        Self.magic + [Envelope.version, kind.rawValue] + keyID.bytes + salt
    }

    /// What every chunk authenticates. The name lets a reader notice a swapped object at its
    /// first chunk. The bucket's prefix isn't part of it, so that a graph's folder can be copied
    /// to another one.
    func associatedData(for name: ObjectName) -> Data { bytes + Data(name.path.utf8) }
}

/// Why an object isn't what its name says: it is damaged, or wasn't written
/// by a holder of the graph's key for this name. It may be damage from
/// transit, so a reader fetches it once more before it counts as invalid.
public enum JunkObject: Error, Equatable {
    case tooShort(length: Int)
    case wrongMagic
    case unknownVersion(UInt8)
    case wrongKind(found: UInt8, expected: ObjectKind)
    case otherKey(KeyID)
    /// No envelope has this length.
    case impossibleLength(Int)
    /// The chunk was altered, or belongs elsewhere: in another place or under another name.
    case chunkDoesNotOpen(index: Int)
    case wrongContentLength(UInt64)
    case paddingNotZero
    case contentDoesNotMatchName

    /// The step of "Opening an envelope" that refuses the object.
    public var step: Int {
        switch self {
        case .tooShort, .wrongMagic: 1
        case .unknownVersion: 2
        case .wrongKind: 3
        case .otherKey: 4
        case .impossibleLength, .chunkDoesNotOpen, .wrongContentLength, .paddingNotZero: 5
        case .contentDoesNotMatchName: 6
        }
    }
}

extension JunkObject: CustomStringConvertible, LocalizedError {
    public var errorDescription: String? { description }

    public var description: String {
        "The stored object can't be used: \(reason) (junk, step \(step))"
    }

    /// Follows a colon.
    public var reason: String {
        switch self {
        case .tooShort(let length): "it is too short (\(length) bytes)"
        case .wrongMagic: "it isn't an encrypted object of a graph"
        case .unknownVersion(let version): "it has an unknown envelope version (\(version))"
        case .wrongKind(let found, let expected):
            "it holds another kind of object (\(found)) than its name says "
                + "(\(expected), \(expected.rawValue))"
        case .otherKey(let id): "it was encrypted with another key (\(id))"
        case .impossibleLength(let length): "its length (\(length) bytes) is wrong"
        case .chunkDoesNotOpen(let index):
            "it was altered, belongs under another name, or was encrypted with a wrong key "
                + "(chunk \(index))"
        case .wrongContentLength(let length):
            "the content length inside (\(length) bytes) doesn't fit it"
        case .paddingNotZero: "its padding isn't empty"
        case .contentDoesNotMatchName: "its content belongs under another name"
        }
    }
}
