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
    public let salt: String
    public let content: VectorContent
    public let length: Int
    public let sha256: String
}
