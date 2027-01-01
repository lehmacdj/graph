import CryptoKit
import Foundation
import GraphEncryption
import GraphStore

/// Bytes in docs/storage-sync-vectors, whose README describes them under "Long
/// bytes".
public struct VectorPiece: Decodable, Sendable {
    let hex: String?
    let patternLength: Int?
    let `repeat`: String?
    let count: Int?
    let numbersBelow: UInt64?
    let before, after: String?

    func append(to bytes: inout [UInt8]) throws {
        if let hex {
            try bytes += decoded(hex)
        } else if let patternLength {
            bytes += pattern(patternLength)
        } else if let unit = `repeat`, let count {
            let unit = try decoded(unit)
            bytes.reserveCapacity(bytes.count + unit.count * count)
            for _ in 0..<count { bytes += unit }
        } else if let numbersBelow, let before, let after {
            let (before, after) = (try decoded(before), try decoded(after))
            for number in 0..<numbersBelow {
                bytes += before
                withUnsafeBytes(of: number.bigEndian) { bytes += $0 }
                bytes += after
            }
        } else {
            throw WrongVectorBytes(reason: "a piece of an unknown form")
        }
    }
}

public struct WrongVectorBytes: Error {
    let reason: String
}

private func decoded(_ hex: String) throws -> [UInt8] {
    guard let bytes = Data(hex: hex) else { throw WrongVectorBytes(reason: "not hex: \(hex)") }
    return [UInt8](bytes)
}

/// Bytes given as hex, or in pieces with their length and hash.
public func vectorBytes(
    hex: String?, pieces: [VectorPiece]?, length: Int?, sha256: String?
) throws -> Data {
    if let hex { return Data(try decoded(hex)) }
    guard let pieces else { throw WrongVectorBytes(reason: "neither hex nor pieces") }
    var joined: [UInt8] = []
    for piece in pieces { try piece.append(to: &joined) }
    let bytes = Data(joined)
    guard bytes.count == length, ContentHash(of: bytes).hex == sha256 else {
        throw WrongVectorBytes(reason: "another length or hash than the vector says")
    }
    return bytes
}

/// Bytes of which byte i is i mod 251.
public func pattern(_ length: Int) -> Data { Data((0..<length).map { UInt8($0 % 251) }) }

/// What an envelope in encryption.json seals.
public struct VectorContent: Decodable, Sendable {
    let hex: String?
    let patternLength: Int?
    let pieces: [VectorPiece]?
    let length: Int?
    public let sha256: String?

    public func bytes() throws -> Data {
        if let patternLength { return pattern(patternLength) }
        return try vectorBytes(hex: hex, pieces: pieces, length: length, sha256: sha256)
    }
}

/// An envelope that is given by what it seals.
public struct VectorEnvelope: Decodable, Sendable {
    let salt: String
    let objectName: String
    let content: VectorContent
    let length: Int
    let sha256: String

    public func bytes(keys: GraphKeys) throws -> Data {
        guard let name = ObjectName(path: objectName), let salt = Data(hex: salt) else {
            throw WrongVectorBytes(reason: "not a name or a salt: \(objectName), \(salt)")
        }
        let sealed = try sealWithoutCheck(content.bytes(), as: name, keys: keys, salt: salt)
        guard sealed.count == length, ContentHash(of: sealed).hex == sha256 else {
            throw WrongVectorBytes(reason: "sealed, it has another length or hash")
        }
        return sealed
    }
}

/// Seals content also under a name that it doesn't fit, which `EnvelopeSealer` refuses.
/// - Parameter lastByte: of the padding, which has to be 0.
public func sealWithoutCheck(
    _ content: Data, as name: ObjectName, keys: GraphKeys,
    salt: Data = Data(repeating: 7, count: 32), lastByte: UInt8 = 0
) throws -> Data {
    let kind = name.kind.rawValue
    let header = Data("gso".utf8) + [1, kind] + keys.id.bytes + salt
    let encryptionKey = HKDF<SHA256>.deriveKey(
        inputKeyMaterial: SymmetricKey(data: keys.key.bytes), salt: keys.graph.bytes,
        info: Data("io.github.lehmacdj.graph v1 object encryption".utf8), outputByteCount: 32)
    let objectKey = SymmetricKey(
        data: Data(HMAC<SHA256>.authenticationCode(for: [kind] + salt, using: encryptionKey)))

    let body = EnvelopeHeader.objectLength(forContentOf: content.count) - header.count
    let (chunkLength, tagLength) = (65_536, 16)
    let chunks = (body - 1) / (chunkLength + tagLength) + 1
    var framed = withUnsafeBytes(of: UInt64(content.count).bigEndian) { Data($0) } + content
    framed.append(Data(count: body - chunks * tagLength - framed.count))
    if lastByte != 0 { framed[framed.count - 1] = lastByte }

    var sealed = header
    for index in 0..<chunks {
        let number = withUnsafeBytes(of: UInt64(index).bigEndian) { Data($0) }
        let box = try ChaChaPoly.seal(
            framed.dropFirst(index * chunkLength).prefix(chunkLength), using: objectKey,
            nonce: .init(data: Data(count: 3) + number + [index == chunks - 1 ? 1 : 0]),
            authenticating: header + Data(name.path.utf8))
        sealed += box.ciphertext + box.tag
    }
    return sealed
}
