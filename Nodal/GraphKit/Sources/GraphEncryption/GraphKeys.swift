import CryptoKit
import Foundation
import GraphStore
import Security

/// The 32 random bytes that everything a synced graph has in object storage
/// is encrypted with. A graph keeps its key for life.
public struct GraphKey: Sendable, Equatable {
    public static let byteCount = 32

    /// Private so that no description or log prints the key by accident.
    let secret: SymmetricKey

    /// Nil unless there are exactly 32 bytes.
    public init?(bytes: some ContiguousBytes) {
        secret = SymmetricKey(data: bytes)
        guard secret.bitCount == Self.byteCount * 8 else { return nil }
    }

    /// A new key from the system's cryptographic random source.
    public static func random() throws(RandomSourceError) -> GraphKey {
        GraphKey(bytes: try randomBytes(byteCount))!
    }

    /// The key itself, to store it in the Keychain.
    public var bytes: Data { secret.withUnsafeBytes { Data($0) } }
}

extension GraphKey: CustomStringConvertible, CustomReflectable {
    public var description: String { "GraphKey(hidden)" }
    public var customMirror: Mirror { Mirror(self, children: []) }
}

/// Names a graph key in envelope headers, the Keychain and messages, and
/// reveals nothing about it.
public struct KeyID: FixedBytesIdentifier {
    public static let byteCount = 16
    public let bytes: Data
    public init(uncheckedBytes: Data) { bytes = uncheckedBytes }
}

/// A graph's key with what is derived from it
/// (docs/storage-sync-next/encryption.md, Graph keys).
public struct GraphKeys: Sendable {
    public let graph: GraphID
    public let key: GraphKey
    public let id: KeyID
    let encryptionKey: SymmetricKey
    let nameKey: SymmetricKey

    public init(graph: GraphID, key: GraphKey) {
        func derive(_ purpose: String, _ byteCount: Int) -> SymmetricKey {
            HKDF<SHA256>.deriveKey(
                inputKeyMaterial: key.secret, salt: graph.bytes,
                info: Data("io.github.lehmacdj.graph v1 \(purpose)".utf8),
                outputByteCount: byteCount)
        }
        self.graph = graph
        self.key = key
        id = KeyID(uncheckedBytes: derive("key id", KeyID.byteCount).withUnsafeBytes { Data($0) })
        encryptionKey = derive("object encryption", 32)
        nameKey = derive("object names", 32)
    }

    /// The key in a stored item that is filed under `id`. An item that holds
    /// anything else must not be used: valid objects would look like junk.
    public init(graph: GraphID, storedKey: Data, id: KeyID) throws(InvalidKeyItem) {
        guard let key = GraphKey(bytes: storedKey) else {
            throw InvalidKeyItem(graph: graph, id: id)
        }
        self.init(graph: graph, key: key)
        guard self.id == id else { throw InvalidKeyItem(graph: graph, id: id) }
    }

    /// The key that seals the chunks of one envelope.
    func objectKey(kind: ObjectKind, salt: Data) -> SymmetricKey {
        var hmac = HMAC<SHA256>(key: encryptionKey)
        hmac.update(data: [kind.rawValue])
        hmac.update(data: salt)
        return SymmetricKey(data: hmac.finalize())
    }
}

/// A stored key item whose bytes aren't the key that its name says.
public struct InvalidKeyItem: Error, Equatable, CustomStringConvertible, LocalizedError {
    public let graph: GraphID
    public let id: KeyID

    public var description: String {
        "The stored key \(id) of graph \(graph) is damaged: it doesn't hold the key "
            + "that its name says, so it can't be used (invalid-key-item)"
    }

    public var errorDescription: String? { description }
}

/// The system's random source failed; `status` is its `OSStatus`.
public struct RandomSourceError: Error, Equatable, CustomStringConvertible, LocalizedError {
    public let status: Int32

    public var description: String {
        "The system couldn't provide random bytes for encryption (OSStatus \(status))"
    }

    public var errorDescription: String? { description }
}

func randomBytes(_ count: Int) throws(RandomSourceError) -> Data {
    var bytes = [UInt8](repeating: 0, count: count)
    let status = SecRandomCopyBytes(kSecRandomDefault, count, &bytes)
    guard status == errSecSuccess else { throw RandomSourceError(status: status) }
    return Data(bytes)
}
