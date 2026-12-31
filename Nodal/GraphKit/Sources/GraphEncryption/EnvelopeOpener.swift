import CryptoKit
import Foundation

/// Opens one object chunk by chunk as its bytes arrive, holding at most one
/// incomplete chunk.
///
/// The content that `open` returns is authentic but provisional: the object
/// may still turn out to be cut off, or not to be what its name stands for. Keep it
/// where nothing uses it, such as a temporary file, until `finish` returns.
public struct EnvelopeOpener: Sendable {
    private let name: ObjectName
    private let length: Int
    private let keys: GraphKeys

    private var header: (associatedData: Data, objectKey: SymmetricKey)?
    private var paddedLength = 0
    private var chunkCount = 0
    private var buffer = Data()
    private var received = 0
    private var nextChunk = 0
    /// What is left of the content, once the first chunk has told its length.
    private var contentLeft = 0
    private var check: NameCheck
    private var failure: (any Error)?

    /// `length` is the length of the whole object, from the response or the
    /// listing.
    public init(name: ObjectName, length: Int, keys: GraphKeys) throws(JunkObject) {
        guard length >= Envelope.minimumLength else { throw .tooShort(length: length) }
        self.name = name
        self.length = length
        self.keys = keys
        check = NameCheck(name: name, keys: keys)
    }

    /// Takes the next bytes of the object, however many, and returns the
    /// content of the chunks they complete. Throws `JunkObject` as soon as the
    /// object is known to be junk, and `WrongTransferLength` for bytes past
    /// its length. After an error, it throws the same error again.
    public mutating func open(_ bytes: Data) throws -> Data {
        if let failure { throw failure }
        do {
            return try openChunks(bytes)
        } catch {
            failure = error
            throw error
        }
    }

    /// Call after the last bytes. Only when this returns is the content valid.
    public mutating func finish() throws {
        if let failure { throw failure }
        guard received == length else {
            throw WrongTransferLength(expected: length, received: received)
        }
        guard check.matches else { throw JunkObject.contentDoesNotMatchName }
    }

    private mutating func openChunks(_ bytes: Data) throws -> Data {
        received += bytes.count
        guard received <= length else {
            throw WrongTransferLength(expected: length, received: received)
        }
        buffer.append(bytes)
        if header == nil {
            guard buffer.count >= EnvelopeHeader.length else { return Data() }
            try readHeader()
        }
        var content = Data()
        while nextChunk < chunkCount {
            let isLast = nextChunk == chunkCount - 1
            let size = isLast
                ? paddedLength - nextChunk * Envelope.chunkLength
                    + Envelope.authenticationTagLength
                : Envelope.sealedChunkLength
            guard buffer.count >= size else { break }
            content.append(try openChunk(buffer.prefix(size), isLast: isLast))
            buffer = buffer.dropFirst(size)
            nextChunk += 1
        }
        buffer = Data(buffer)  // lets go of the bytes that are done
        return content
    }

    private mutating func readHeader() throws {
        let header = try EnvelopeHeader(of: buffer, expecting: name.kind)
        guard header.keyID == keys.id else { throw JunkObject.otherKey(header.keyID) }
        buffer = buffer.dropFirst(EnvelopeHeader.length)
        self.header = (
            header.associatedData(for: name),
            keys.objectKey(kind: header.kind, salt: header.salt))

        let body = length - EnvelopeHeader.length
        chunkCount = (body - 1) / Envelope.sealedChunkLength + 1
        paddedLength = body - chunkCount * Envelope.authenticationTagLength
        // The last chunk must hold at least one byte.
        guard paddedLength > (chunkCount - 1) * Envelope.chunkLength else {
            throw JunkObject.impossibleLength(length)
        }
    }

    /// Opens a chunk and returns the part of the content in it.
    private mutating func openChunk(_ sealed: Data, isLast: Bool) throws -> Data {
        guard let header,
            let box = try? ChaChaPoly.SealedBox(
                nonce: Envelope.nonce(chunk: nextChunk, isLast: isLast),
                ciphertext: sealed.dropLast(Envelope.authenticationTagLength),
                tag: sealed.suffix(Envelope.authenticationTagLength)),
            var plaintext = try? ChaChaPoly.open(
                box, using: header.objectKey, authenticating: header.associatedData)
        else { throw JunkObject.chunkDoesNotOpen(index: nextChunk) }

        if nextChunk == 0 {
            let contentLength = plaintext.prefix(Envelope.frameLength)
                .reduce(UInt64(0)) { $0 << 8 | UInt64($1) }
            let frameLength = UInt64(Envelope.frameLength)
            let padded = UInt64(paddedLength)
            guard contentLength <= padded - frameLength,
                Envelope.padme(contentLength + frameLength) == padded
            else { throw JunkObject.wrongContentLength(contentLength) }
            contentLeft = Int(contentLength)
            plaintext = plaintext.dropFirst(Envelope.frameLength)
        }
        let content = plaintext.prefix(contentLeft)
        guard plaintext.dropFirst(content.count).allSatisfy({ $0 == 0 }) else {
            throw JunkObject.paddingNotZero
        }
        contentLeft -= content.count
        check.update(content)
        return content
    }
}

/// The transfer delivered another number of bytes than the object has. This
/// says nothing about the stored object, so it isn't junk.
public struct WrongTransferLength: Error, Equatable, CustomStringConvertible, LocalizedError {
    public let expected: Int
    public let received: Int

    public var description: String {
        "The download is incomplete or inconsistent: it delivered \(received) of "
            + "\(expected) bytes (wrong-transfer-length)"
    }

    public var errorDescription: String? { description }
}

extension GraphKeys {
    /// Opens an object that is small enough to hold in memory.
    public func open(_ object: Data, as name: ObjectName) throws -> Data {
        var opener = try EnvelopeOpener(name: name, length: object.count, keys: self)
        let content = try opener.open(object)
        try opener.finish()
        return content
    }
}
