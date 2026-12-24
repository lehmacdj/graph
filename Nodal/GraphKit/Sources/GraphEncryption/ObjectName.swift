import CryptoKit
import Foundation
import GraphStore

/// What an envelope holds, as numbered in its header. 3, 4 and 7 to 9 are
/// reserved; later kinds start at 10.
public enum ObjectKind: UInt8, Sendable, CaseIterable {
    case segment = 1
    case blob = 2
    case status = 5
    case directory = 6
}

/// The SHA-256 hash of a blob's content.
public struct ContentHash: FixedBytesIdentifier {
    public static let byteCount = 32
    public let bytes: Data
    public init(uncheckedBytes: Data) { bytes = uncheckedBytes }

    public init(of content: some DataProtocol) {
        self.init(uncheckedBytes: Data(SHA256.hash(data: content)))
    }
}

/// Computes a content hash piece by piece.
public struct ContentHasher: Sendable {
    private var hasher = SHA256()

    public init() {}

    public mutating func update(_ content: some DataProtocol) { hasher.update(data: content) }

    public var hash: ContentHash { ContentHash(uncheckedBytes: Data(hasher.finalize())) }
}

/// Names a blob in object storage: a keyed hash of its content hash.
public struct BlobTag: FixedBytesIdentifier {
    public static let byteCount = 32
    public let bytes: Data
    public init(uncheckedBytes: Data) { bytes = uncheckedBytes }
}

/// The part of a segment's content tag that its name carries.
public struct TagPrefix: FixedBytesIdentifier {
    public static let byteCount = 16
    public let bytes: Data
    public init(uncheckedBytes: Data) { bytes = uncheckedBytes }
}

/// Computes the tag in the name of a segment from its plaintext, piece by
/// piece.
public struct ContentTagger: Sendable {
    private var hmac: HMAC<SHA256>

    fileprivate init(kind: ObjectKind, keys: GraphKeys) {
        hmac = HMAC(key: keys.nameKey)
        hmac.update(data: [kind.rawValue])
    }

    public mutating func update(_ content: some DataProtocol) { hmac.update(data: content) }

    /// The full content tag, 32 bytes.
    var contentTag: Data { Data(hmac.finalize()) }

    public var tagPrefix: TagPrefix {
        TagPrefix(uncheckedBytes: Data(contentTag.prefix(TagPrefix.byteCount)))
    }
}

extension GraphKeys {
    // There is no tagger for blobs: they share a domain byte with their
    // content tags, which is safe only while no blob is named by one.
    public var segmentTagger: ContentTagger { ContentTagger(kind: .segment, keys: self) }

    public func blobTag(_ hash: ContentHash) -> BlobTag {
        var hmac = HMAC<SHA256>(key: nameKey)
        hmac.update(data: [ObjectKind.blob.rawValue])
        hmac.update(data: hash.bytes)
        return BlobTag(uncheckedBytes: Data(hmac.finalize()))
    }
}

/// The name of an object under `<prefix>/<graph id hex>/`
/// (docs/storage-sync-next/object-storage.md, Layout).
public enum ObjectName: Hashable, Sendable {
    /// `positions` are those that it takes in the log of the device, from 1
    /// and below 2^63.
    case segment(device: DeviceID, positions: ClosedRange<UInt64>, tag: TagPrefix)
    case blob(BlobTag)
    case status(DeviceID)
    case directory

    public var kind: ObjectKind {
        switch self {
        case .segment: .segment
        case .blob: .blob
        case .status: .status
        case .directory: .directory
        }
    }

    public var path: String {
        switch self {
        case .segment(let device, let positions, let tag):
            "ops/v1/\(device.hex)/\(Self.padded(positions.upperBound))-"
                + "\(Self.padded(positions.lowerBound))-\(tag.hex).seg"
        case .blob(let tag): "blobs/v1/\(tag.hex)"
        case .status(let device): "devices/v1/\(device.hex)"
        case .directory: "devices/v1/directory"
        }
    }

    /// Nil for a path that names no object of format version 1, such as a
    /// segment name whose first position is 0 or above its last.
    public init?(path: String) {
        guard let name = Self.parse(path), name.path == path else { return nil }
        self = name
    }

    /// Reads the parts; comparing with `path` then refuses other spellings
    /// of them, such as upper-case hex or missing zeros.
    private static func parse(_ path: String) -> ObjectName? {
        let parts = path.split(separator: "/", omittingEmptySubsequences: false)
        guard let file = parts.last else { return nil }
        let fields = file.prefix { $0 != "." }.split(separator: "-")
        switch (parts.first, parts.count) {
        case ("ops", 4):
            guard let device = DeviceID(hex: String(parts[2])), fields.count == 3,
                let last = UInt64(fields[0]), let first = UInt64(fields[1]),
                first >= 1, first <= last, last <= UInt64(Int64.max),
                let tag = TagPrefix(hex: String(fields[2]))
            else { return nil }
            return .segment(device: device, positions: first...last, tag: tag)
        case ("blobs", 3):
            return BlobTag(hex: String(file)).map(ObjectName.blob)
        case ("devices", 3):
            if file == "directory" { return .directory }
            return DeviceID(hex: String(file)).map(ObjectName.status)
        default:
            return nil
        }
    }

    /// 20 digits, so that names sort by number.
    private static func padded(_ number: UInt64) -> String {
        let digits = String(number)
        return String(repeating: "0", count: 20 - digits.count) + digits
    }
}
