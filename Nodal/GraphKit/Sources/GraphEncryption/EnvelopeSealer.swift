import CryptoKit
import Foundation

/// Seals the content of one object chunk by chunk, holding one chunk at a
/// time.
///
/// The last piece comes only after the whole content was read again and
/// belongs under the name. If the content changed since its name was computed,
/// `next()` throws first, so an upload is abandoned before it is complete.
///
/// It can't be copied, because two copies could seal different bytes with one
/// key and nonce.
public struct EnvelopeSealer: ~Copyable {
    /// The length of the envelope, for the upload's `Content-Length`.
    public let length: Int

    private let header: Data
    private let associatedData: Data
    private let objectKey: SymmetricKey
    private let contentLength: Int
    private let paddedLength: Int
    private let chunkCount: Int
    private let read: (Int) throws -> Data

    private var nextChunk = 0
    private var contentRead = 0
    private var check: NameCheck
    private var checked = false
    private var failure: (any Error)?

    /// `read(n)` returns the next 1 to `n` bytes of the content, and no bytes
    /// at its end.
    public init(
        name: ObjectName, contentLength: Int, keys: GraphKeys,
        read: @escaping (_ maximumLength: Int) throws -> Data
    ) throws(RandomSourceError) {
        self.init(
            name: name, contentLength: contentLength, keys: keys,
            salt: try randomBytes(Envelope.saltLength), read: read)
    }

    /// Only the test vectors choose a salt. A salt must never be used twice.
    init(
        name: ObjectName, contentLength: Int, keys: GraphKeys, salt: Data,
        read: @escaping (_ maximumLength: Int) throws -> Data
    ) {
        precondition(contentLength >= 0)
        let header = EnvelopeHeader(kind: name.kind, keyID: keys.id, salt: salt)
        self.header = header.bytes
        associatedData = header.associatedData(for: name)
        self.contentLength = contentLength
        self.read = read
        objectKey = keys.objectKey(kind: name.kind, salt: salt)
        paddedLength = Int(Envelope.padme(UInt64(contentLength) + UInt64(Envelope.frameLength)))
        chunkCount = Envelope.chunkCount(paddedLength: paddedLength)
        length = EnvelopeHeader.objectLength(forContentOf: contentLength)
        check = NameCheck(name: name, keys: keys)
    }

    /// The next piece of the envelope, or nil after the last. After an error,
    /// it throws the same error again.
    public mutating func next() throws -> Data? {
        if let failure { throw failure }
        guard nextChunk < chunkCount else { return nil }
        do {
            return try sealChunk()
        } catch {
            failure = error
            throw error
        }
    }

    private mutating func sealChunk() throws -> Data {
        let size = min(
            Envelope.chunkLength, paddedLength - nextChunk * Envelope.chunkLength)
        var plaintext = Data(capacity: size)
        if nextChunk == 0 { plaintext.append(Envelope.bigEndian(UInt64(contentLength))) }
        while plaintext.count < size, contentRead < contentLength {
            let wanted = min(size - plaintext.count, contentLength - contentRead)
            let piece = try read(wanted)
            guard !piece.isEmpty else { throw SealingError.contentChanged }
            precondition(piece.count <= wanted, "read returned more than it was asked for")
            check.update(piece)
            contentRead += piece.count
            plaintext.append(piece)
        }
        if contentRead == contentLength, !checked {
            guard try read(1).isEmpty, check.matches else { throw SealingError.contentChanged }
            checked = true
        }
        plaintext.append(Data(count: size - plaintext.count))

        let box = try ChaChaPoly.seal(
            plaintext, using: objectKey,
            nonce: Envelope.nonce(chunk: nextChunk, isLast: nextChunk == chunkCount - 1),
            authenticating: associatedData)
        var piece = nextChunk == 0 ? header : Data()
        piece.append(box.ciphertext)
        piece.append(box.tag)
        nextChunk += 1
        return piece
    }
}

public enum SealingError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// The content has another length than announced, or doesn't belong under
    /// the name.
    case contentChanged

    public var description: String {
        "The content doesn't match the name it should be stored under: it is damaged, "
            + "or changed while it was being read. Nothing was stored (content-changed)"
    }

    public var errorDescription: String? { description }
}

extension GraphKeys {
    /// Seals content that is small enough to hold in memory.
    public func seal(_ content: Data, as name: ObjectName) throws -> Data {
        try seal(content, as: name, salt: randomBytes(Envelope.saltLength))
    }

    func seal(_ content: Data, as name: ObjectName, salt: Data) throws -> Data {
        var rest = content
        var sealer = EnvelopeSealer(
            name: name, contentLength: content.count, keys: self, salt: salt
        ) { maximumLength in
            defer { rest = rest.dropFirst(maximumLength) }
            return rest.prefix(maximumLength)
        }
        var envelope = Data(capacity: sealer.length)
        while let piece = try sealer.next() { envelope.append(piece) }
        return envelope
    }
}
