import CryptoKit
import Foundation
import GraphStore

/// Checks that content belongs under an object name, reading it in pieces:
/// step 6 of opening an envelope. Sealing runs the same check, so that no
/// writer uploads an object that every reader refuses.
struct NameCheck {
    private enum State {
        case tag(ContentTagger, TagPrefix)
        case blob(SHA256, BlobTag)
        /// A status or directory, which names its graph (and device) in its
        /// first elements. Only the start of the content is kept.
        case record(start: Data, device: DeviceID?)
    }

    private let keys: GraphKeys
    private var state: State

    init(name: ObjectName, keys: GraphKeys) {
        self.keys = keys
        state = switch name {
        case .segment(_, _, let tag): .tag(keys.segmentTagger, tag)
        case .snapshot(_, let tag): .tag(keys.snapshotTagger, tag)
        case .blob(let tag): .blob(SHA256(), tag)
        case .status(let device): .record(start: Data(), device: device)
        case .directory: .record(start: Data(), device: nil)
        }
    }

    mutating func update(_ content: Data) {
        switch state {
        case .tag(var tagger, let expected):
            tagger.update(content)
            state = .tag(tagger, expected)
        case .blob(var hasher, let expected):
            hasher.update(data: content)
            state = .blob(hasher, expected)
        case .record(var start, let device):
            start.append(content.prefix(RecordStart.maximumLength - start.count))
            state = .record(start: start, device: device)
        }
    }

    /// Whether the content given so far, as a whole, belongs under the name.
    var matches: Bool {
        switch state {
        case .tag(let tagger, let expected):
            return tagger.tagPrefix == expected
        case .blob(let hasher, let expected):
            let hash = ContentHash(uncheckedBytes: Data(hasher.finalize()))
            return keys.blobTag(hash) == expected
        case .record(let start, let device):
            var record = RecordStart(rest: start)
            guard record.head(major: 4) != nil, let version = record.head(major: 0) else {
                return false
            }
            // The elements of a newer version may differ. Its reader reports
            // that an upgrade is needed, which must not look like junk.
            if version != 1 { return true }
            guard record.bytes16() == keys.graph.bytes else { return false }
            return device == nil || record.bytes16() == device?.bytes
        }
    }
}

/// Reads the first elements of a status or directory. Decoding all of it is
/// left to its own reader, which ignores later elements that it doesn't know.
private struct RecordStart {
    /// An array head, a version, a graph id and a device id.
    static let maximumLength = 9 + 9 + 17 + 17

    var rest: Data

    /// The argument of a CBOR head of the major type, in its shortest form.
    mutating func head(major: UInt8) -> UInt64? {
        guard let first = rest.popFirst(), first >> 5 == major else { return nil }
        let info = first & 0x1f
        if info < 24 { return UInt64(info) }
        guard info < 28 else { return nil }
        let size = 1 << Int(info - 24)
        guard rest.count >= size else { return nil }
        let argument = rest.prefix(size).reduce(UInt64(0)) { $0 << 8 | UInt64($1) }
        rest = rest.dropFirst(size)
        let smallest: UInt64 = size == 1 ? 24 : 1 << UInt64(size * 4)
        return argument >= smallest ? argument : nil
    }

    mutating func bytes16() -> Data? {
        guard head(major: 2) == 16, rest.count >= 16 else { return nil }
        defer { rest = rest.dropFirst(16) }
        return Data(rest.prefix(16))
    }
}
