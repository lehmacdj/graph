import Foundation
import GraphEncryption
import GraphStore

/// What a reader makes of the bytes of an operation
/// (docs/storage-sync-next/unknown-and-invalid-operations.md).
public enum OperationVerdict: Equatable, Sendable {
    case valid(OperationHeader)
    /// A newer program wrote it. It waits whole for an upgrade, and so do the
    /// later operations of its device.
    case waits(OperationID, UnknownPart)
    /// It applies as nothing.
    case invalid(OperationID, reason: String)
    /// Its segment is invalid.
    case noIdentity(reason: String)

    public var id: OperationID? {
        switch self {
        case .valid(let header): header.id
        case .waits(let id, _), .invalid(let id, _): id
        case .noIdentity: nil
        }
    }
}

/// What a valid operation says besides its actions.
public struct OperationHeader: Equatable, Sendable {
    public var id: OperationID
    public var timestamp: HLC
    public var isImport: Bool
    public var actionCount: Int

    package init(id: OperationID, timestamp: HLC, isImport: Bool, actionCount: Int) {
        self.id = id
        self.timestamp = timestamp
        self.isImport = isImport
        self.actionCount = actionCount
    }

    /// What an encoded operation has before and after its actions.
    package var encodedAroundActions: (before: Data, after: Data) {
        var out: [UInt8] = []
        CBOR.appendHead(major: 5, argument: isImport ? 7 : 6, to: &out)
        for (key, value) in [
            CBOR.unsigned(LogOperation.formatVersion), .bytes(id.device.bytes), .unsigned(id.seq),
            .integer(timestamp.wall), .unsigned(UInt64(timestamp.counter)),
        ].enumerated() {
            CBOR.unsigned(UInt64(key)).encode(into: &out)
            value.encode(into: &out)
        }
        CBOR.unsigned(5).encode(into: &out)
        CBOR.appendHead(major: 4, argument: UInt64(actionCount), to: &out)
        return (Data(out), isImport ? CBOR.unsigned(6).encoded() + CBOR.true.encoded() : Data())
    }
}

/// The first part of an operation that this version doesn't know.
public enum UnknownPart: Equatable, Sendable {
    case formatVersion(UInt64)
    case actionKind(UInt64)
    /// A key of the operation, or of the action at `action`.
    case key(CBOR, action: Int?)
}

extension LogOperation {
    /// Reads an operation from its bytes, one item at a time.
    ///
    /// `onAction` gets each action that is valid by itself, with its index,
    /// before the verdict on the whole is known. Read once without it, and
    /// apply the actions in a second pass only if the operation is valid.
    ///
    /// Throws only what the source or `onAction` throws.
    public static func read(
        _ source: ByteSource, onAction: (Int, LogAction) throws -> Void = { _, _ in }
    ) throws -> OperationVerdict {
        try read(source, itemCap: ItemReader.itemCap, onAction: onAction)
    }

    package static func read(
        _ source: ByteSource, itemCap: Int,
        onAction: (Int, LogAction) throws -> Void = { _, _ in }
    ) throws -> OperationVerdict {
        var reader = OperationReader(ItemReader(source, itemCap: itemCap))
        do {
            try reader.readMap(onAction: onAction)
        } catch let error as MalformedBytes {
            return .noIdentity(reason: error.reason)
        }
        return reader.verdict
    }

    /// The operation in the bytes if it is valid. For operations that are
    /// small enough to hold in memory.
    public static func decode(_ bytes: Data) -> (verdict: OperationVerdict, valid: LogOperation?) {
        var actions: [LogAction] = []
        // Neither the source nor the closure throws.
        let verdict = try! read(ByteSource(bytes)) { actions.append($1) }
        guard case .valid(let header) = verdict else { return (verdict, nil) }
        return (
            verdict,
            LogOperation(
                id: header.id, timestamp: header.timestamp, isImport: header.isImport,
                actions: actions)
        )
    }
}

/// Reads an operation's map and collects what decides its verdict.
private struct OperationReader {
    private var items: ItemReader
    /// The values of keys 0 to 6 that aren't arrays.
    private var fields: [UInt64: CBOR] = [:]
    private var actionCount: Int?
    private var unknown: UnknownPart?
    private var problem: String?

    init(_ items: ItemReader) { self.items = items }

    mutating func readMap(onAction: (Int, LogAction) throws -> Void) throws {
        // Every entry takes at least two bytes.
        guard let count = try items.countHead(5, bytesPerElement: 2) else {
            throw MalformedBytes(reason: "It isn't a map")
        }
        var previousKey: Data?
        for _ in 0..<count {
            let (key, encoding) = try items.itemWithEncoding(depth: 1)
            if let previousKey, !previousKey.lexicographicallyPrecedes(encoding) {
                throw MalformedBytes(reason: "Its keys aren't in order, each once")
            }
            previousKey = encoding
            try readValue(of: key, onAction: onAction)
        }
        try items.checkEnd()
    }

    private mutating func readValue(
        of key: CBOR, onAction: (Int, LogAction) throws -> Void
    ) throws {
        let known = key.unsignedValue.flatMap { $0 <= 6 ? $0 : nil }
        if known == nil { unknown = unknown ?? .key(key, action: nil) }
        // The head of an array isn't part of an item, and its elements are.
        guard let count = try items.countHead(4, bytesPerElement: 1) else {
            let value = try items.item(depth: 1)
            if let known { fields[known] = value }
            return
        }
        for index in 0..<count {
            let element = try items.item(depth: 2)
            if known == 5, let action = readAction(element, at: index) {
                try onAction(index, action)
            }
        }
        if known == 5 {
            actionCount = count
        } else if let known {
            fields[known] = .array([])  // no other field is an array
        }
    }

    private mutating func readAction(_ element: CBOR, at index: Int) -> LogAction? {
        var fields = FieldReader(element)
        let action = fields.action()
        if let part = fields.unknown {
            unknown = unknown ?? (part.kind.map(UnknownPart.actionKind)
                ?? part.key.map { .key($0, action: index) })
            return nil
        }
        if action == nil, problem == nil {
            problem = "Action \(index): \(fields.problem ?? "it is malformed")"
        }
        return action
    }

    /// After `readMap`. The order of the checks is that of the table in
    /// unknown-and-invalid-operations.md.
    var verdict: OperationVerdict {
        guard let version = fields[0]?.unsignedValue,
            let device = fields[1]?.bytesValue.flatMap(DeviceID.init(bytes:)),
            let seq = fields[2]?.unsignedValue, seq >= 1, seq < OperationID.integerLimit
        else {
            return .noIdentity(reason: "Its format version, device and seq can't be read")
        }
        let id = OperationID(device: device, seq: seq)
        if version != LogOperation.formatVersion { return .waits(id, .formatVersion(version)) }
        if let unknown { return .waits(id, unknown) }
        guard let wall = fields[3]?.int64Value,
            let counter = fields[4]?.unsignedValue.flatMap(UInt32.init(exactly:))
        else { return .invalid(id, reason: "Its clock is missing or malformed") }
        guard fields[6] == nil || fields[6] == .true else {
            return .invalid(id, reason: "Its import flag isn't true")
        }
        guard let actionCount else {
            return .invalid(id, reason: "Its actions are missing or not an array")
        }
        if let problem { return .invalid(id, reason: problem) }
        return .valid(
            OperationHeader(
                id: id, timestamp: HLC(wall: wall, counter: counter),
                isImport: fields[6] != nil, actionCount: actionCount))
    }
}

/// Reads the fields of one action.
private struct FieldReader {
    private var entries: [(key: CBOR, value: CBOR)] = []
    private(set) var problem: String?
    /// The kind or the first key that this version doesn't know.
    private(set) var unknown: (kind: UInt64?, key: CBOR?)?

    init(_ element: CBOR) {
        switch element {
        case .map(let fields):
            entries = fields.map { (.unsigned($0.key), $0.value) }
        case .otherMap(let fields):
            entries = fields.map { ($0.key, $0.value) }
        default:
            problem = "it isn't a map"
        }
    }

    /// Nil if the action is malformed or not fully known.
    mutating func action() -> LogAction? {
        if problem != nil { return nil }
        guard let kind = field(0)?.unsignedValue, kind < OperationID.integerLimit else {
            // No later version can give it a kind, but a later key still
            // makes the operation wait. Only keys that no action has count.
            findUnknownKey(known: [0, 1, 2, 3, 4, 5, 6])
            return fail("its kind is missing or malformed")
        }
        switch kind {
        case 1:
            findUnknownKey(known: [0, 1, 2, 3])
            guard let edge = edge() else { return nil }
            return .addEdge(edge)
        case 2:
            findUnknownKey(known: [0, 1, 2, 3, 4])
            guard let edge = edge(), let removed = tags(4) else { return nil }
            return .removeEdge(edge, removed: removed)
        case 3:
            findUnknownKey(known: [0, 1, 5, 6])
            guard let node = node(1) else { return nil }
            var created: HLC?
            if let value = field(5) {
                guard let parts = value.arrayValue, parts.count == 2,
                    let wall = parts[0].int64Value,
                    let counter = parts[1].unsignedValue.flatMap(UInt32.init(exactly:))
                else { return fail("its creation time is malformed") }
                created = HLC(wall: wall, counter: counter)
            }
            let fileModified = field(6)
            guard fileModified == nil || fileModified?.int64Value != nil else {
                return fail("its file's modification date is malformed")
            }
            return .addNode(node, created: created, fileModified: fileModified?.int64Value)
        case 4:
            findUnknownKey(known: [0, 1, 4])
            guard let node = node(1), let removed = tags(4) else { return nil }
            return .removeNode(node, removed: removed)
        case 5:
            findUnknownKey(known: [0, 1, 2, 3, 4, 5])
            guard let node = node(1), let content = content(), let replaces = tags(5) else {
                return nil
            }
            return .setData(node, content, replaces: replaces)
        default:
            unknown = (kind, nil)
            return nil
        }
    }

    private mutating func fail<T>(_ reason: String) -> T? {
        problem = problem ?? reason
        return nil
    }

    private func field(_ key: UInt64) -> CBOR? {
        entries.first { $0.key.unsignedValue == key }?.value
    }

    private mutating func findUnknownKey(known: Set<UInt64>) {
        let key = entries.map(\.key).first { key in
            key.unsignedValue.map { !known.contains($0) } ?? true
        }
        if let key { unknown = (nil, key) }
    }

    private func integer(_ value: CBOR) -> UInt64? {
        value.unsignedValue.flatMap { $0 < OperationID.integerLimit ? $0 : nil }
    }

    private mutating func node(_ key: UInt64) -> NodeID? {
        field(key)?.textValue.flatMap(NodeID.init) ?? fail("key \(key) isn't a node id")
    }

    private mutating func edge() -> LogEdge? {
        guard let source = node(1), let label = node(2), let sink = node(3) else { return nil }
        return LogEdge(source: source, label: label, sink: sink)
    }

    /// A list of tags, which must be in order, each once.
    private mutating func tags(_ key: UInt64) -> [ActionTag]? {
        guard let items = field(key)?.arrayValue else {
            return fail("key \(key) isn't a list of tags")
        }
        var tags: [ActionTag] = []
        tags.reserveCapacity(items.count)
        for item in items {
            guard let parts = item.arrayValue, parts.count == 3,
                let device = parts[0].bytesValue.flatMap(DeviceID.init(bytes:)),
                let seq = integer(parts[1]), let index = integer(parts[2])
            else { return fail("key \(key) has a malformed tag") }
            let tag = ActionTag(device: device, seq: seq, index: index)
            if let last = tags.last, !(last < tag) {
                return fail("the tags of key \(key) aren't in order, each once")
            }
            tags.append(tag)
        }
        return tags
    }

    private mutating func content() -> DataContent? {
        let size = field(3), inline = field(4)
        guard let value = field(2) else { return fail("it has no content hash") }
        if case .null = value {
            guard size == nil, inline == nil else {
                return fail("it deletes data and has a size or content")
            }
            return .deleted
        }
        guard let hash = value.bytesValue.flatMap(ContentHash.init(bytes:)) else {
            return fail("its content hash is malformed")
        }
        guard let size = size.flatMap(integer) else {
            return fail("its size is missing or malformed")
        }
        guard let inline else { return .content(hash: hash, size: size, inline: nil) }
        guard let bytes = inline.bytesValue, UInt64(bytes.count) == size,
            ContentHash(of: bytes) == hash
        else { return fail("its inline content doesn't match its hash and size") }
        return .content(hash: hash, size: size, inline: bytes)
    }
}
