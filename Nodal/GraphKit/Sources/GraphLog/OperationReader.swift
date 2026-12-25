import Foundation
import GraphEncryption
import GraphStore

/// What a reader makes of the bytes of an operation
/// (docs/storage-sync-next/unknown-and-invalid-operations.md).
public enum OperationVerdict: Equatable, Sendable {
    case valid(ChangeID, OperationHeader)
    /// A newer program wrote it. It waits whole for an upgrade.
    case waits(ChangeID, UnknownPart)
    /// It applies as nothing. It has its device if key 1 is one.
    case invalid(ChangeID, device: DeviceID?, reason: String)
    /// Nothing can name it, so it is skipped.
    case noID(reason: String)

    public var id: ChangeID? {
        switch self {
        case .valid(let id, _), .waits(let id, _), .invalid(let id, _, _): id
        case .noID: nil
        }
    }
}

/// What a valid operation says besides its actions.
public struct OperationHeader: Equatable, Sendable {
    public var device: DeviceID
    public var previous: ChangeID?
    public var timestamp: HLC
    public var isImport: Bool
    public var random: ChangeRandom
    public var program: String
    public var zone: Int
    public var actionCount: Int

    package init(
        device: DeviceID, previous: ChangeID?, timestamp: HLC, isImport: Bool,
        random: ChangeRandom, program: String, zone: Int, actionCount: Int
    ) {
        self.device = device
        self.previous = previous
        self.timestamp = timestamp
        self.isImport = isImport
        self.random = random
        self.program = program
        self.zone = zone
        self.actionCount = actionCount
    }

    /// What an encoded operation has before the array of its actions, the head
    /// of that array, and what comes after the actions.
    package var encodedAroundActions: (before: Data, count: Data, after: Data) {
        var before: [UInt8] = []
        let keys = 8 + (previous == nil ? 0 : 1) + (isImport ? 1 : 0)
        CBOR.appendHead(major: 5, argument: UInt64(keys), to: &before)
        for (key, value) in [
            (0, CBOR.unsigned(LogOperation.formatVersion)), (1, .bytes(device.bytes)),
            (2, previous.map { .bytes($0.bytes) }), (3, .integer(timestamp.wall)),
            (4, .unsigned(UInt64(timestamp.counter))),
        ] as [(UInt64, CBOR?)] {
            guard let value else { continue }
            CBOR.unsigned(key).encode(into: &before)
            value.encode(into: &before)
        }
        CBOR.unsigned(5).encode(into: &before)
        var count: [UInt8] = []
        CBOR.appendHead(major: 4, argument: UInt64(actionCount), to: &count)
        var after: [UInt8] = []
        if isImport {
            CBOR.unsigned(6).encode(into: &after)
            CBOR.true.encode(into: &after)
        }
        for (key, value) in [
            (7, .bytes(random.bytes)), (8, .text(program)), (9, .integer(Int64(zone))),
        ] as [(UInt64, CBOR)] {
            CBOR.unsigned(key).encode(into: &after)
            value.encode(into: &after)
        }
        return (Data(before), Data(count), Data(after))
    }

    /// The id of the operation with this header and the actions that were
    /// hashed.
    package func id(_ actions: ActionsHasher) -> ChangeID {
        let around = encodedAroundActions
        var map = ContentHasher()
        for part in [around.before, actions.item, around.after] { map.update(part) }
        return ChangeID(of: map)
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
        guard source.count <= maximumSize else {
            return .noID(reason: "It is larger than 4 GiB minus 61 bytes")
        }
        var reader = OperationReader(ItemReader(source, itemCap: itemCap))
        do {
            try reader.readMap(onAction: onAction)
        } catch let error as MalformedBytes {
            return .noID(reason: error.reason)
        }
        return reader.verdict
    }

    /// The operation in the bytes if it is valid. For operations that are
    /// small enough to hold in memory.
    public static func decode(_ bytes: Data) -> (verdict: OperationVerdict, valid: LogOperation?) {
        var actions: [LogAction] = []
        // Neither the source nor the closure throws.
        let verdict = try! read(ByteSource(bytes)) { actions.append($1) }
        guard case .valid(_, let header) = verdict else { return (verdict, nil) }
        return (
            verdict,
            LogOperation(
                device: header.device, previous: header.previous, timestamp: header.timestamp,
                isImport: header.isImport, random: header.random,
                program: header.program, zone: header.zone, actions: actions)
        )
    }
}

/// Reads an operation's map, collects what decides its verdict, and hashes it
/// for the id.
private struct OperationReader {
    private var items: ItemReader
    /// Hashes the map, with the hash of its actions in place of the actions.
    private var hasher = ContentHasher()
    /// The values of keys 0 to 9 that aren't arrays.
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
        hashHead(5, count)
        var previousKey: Data?
        for _ in 0..<count {
            let (key, encoding) = try items.itemWithEncoding(depth: 1)
            if let previousKey, !previousKey.lexicographicallyPrecedes(encoding) {
                throw MalformedBytes(reason: "Its keys aren't in order, each once")
            }
            previousKey = encoding
            hasher.update(encoding)
            try readValue(of: key, onAction: onAction)
        }
        try items.checkEnd()
    }

    private mutating func hashHead(_ major: UInt8, _ count: Int) {
        var head: [UInt8] = []
        CBOR.appendHead(major: major, argument: UInt64(count), to: &head)
        hasher.update(head)
    }

    private mutating func readValue(
        of key: CBOR, onAction: (Int, LogAction) throws -> Void
    ) throws {
        let known = key.unsignedValue.flatMap { $0 <= 9 ? $0 : nil }
        if known == nil { unknown = unknown ?? .key(key, action: nil) }
        // The head of an array isn't part of an item, and its elements are.
        guard let count = try items.countHead(4, bytesPerElement: 1) else {
            let (value, encoding) = try items.itemWithEncoding(depth: 1)
            hasher.update(encoding)
            if let known { fields[known] = value }
            return
        }
        guard known == 5 else {
            hashHead(4, count)
            for _ in 0..<count { hasher.update(try items.itemWithEncoding(depth: 2).encoding) }
            if let known { fields[known] = .array([]) }  // no other field is an array
            return
        }
        var actions = ActionsHasher()
        for index in 0..<count {
            let (element, encoding) = try items.itemWithEncoding(depth: 2)
            actions.add(element, encoding: encoding)
            if let action = readAction(element, at: index) { try onAction(index, action) }
        }
        hasher.update(actions.item)
        actionCount = count
    }

    private mutating func readAction(_ element: CBOR, at index: Int) -> LogAction? {
        var fields = FieldReader(element, at: index)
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
        guard let version = fields[0]?.naturalValue, let actionCount,
            let random = fields[7]?.bytesValue.flatMap(ChangeRandom.init(bytes:))
        else {
            return .noID(reason: "It lacks a format version, actions or random bytes")
        }
        let id = ChangeID(of: hasher)
        if version != LogOperation.formatVersion { return .waits(id, .formatVersion(version)) }
        if let unknown { return .waits(id, unknown) }
        let device = fields[1]?.bytesValue.flatMap(DeviceID.init(bytes:))
        func invalid(_ reason: String) -> OperationVerdict {
            .invalid(id, device: device, reason: reason)
        }
        guard let device else { return invalid("Its device is missing or malformed") }
        let previous = fields[2]?.bytesValue.flatMap(ChangeID.init(bytes:))
        guard fields[2] == nil || previous != nil else {
            return invalid("The id of the change before it is malformed")
        }
        guard let wall = fields[3]?.int64Value,
            let counter = fields[4]?.unsignedValue.flatMap(UInt32.init(exactly:))
        else { return invalid("Its clock is missing or malformed") }
        guard fields[6] == nil || fields[6] == .true else {
            return invalid("Its import flag isn't true")
        }
        guard let program = fields[8]?.textValue else {
            return invalid("Its program is missing or isn't text")
        }
        guard let zone = fields[9]?.int64Value, -1_440 < zone, zone < 1_440 else {
            return invalid("Its time zone is missing or isn't less than a day from UTC")
        }
        if let problem { return invalid(problem) }
        return .valid(
            id,
            OperationHeader(
                device: device, previous: previous,
                timestamp: HLC(wall: wall, counter: counter), isImport: fields[6] != nil,
                random: random, program: program, zone: Int(zone), actionCount: actionCount))
    }
}

/// Reads the fields of one action.
private struct FieldReader {
    /// Of the action in its operation.
    private let index: Int
    private var entries: [(key: CBOR, value: CBOR)] = []
    private(set) var problem: String?
    /// The kind or the first key that this version doesn't know.
    private(set) var unknown: (kind: UInt64?, key: CBOR?)?

    init(_ element: CBOR, at index: Int) {
        self.index = index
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
        guard let kind = field(0)?.naturalValue else {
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
            let tag: ActionTag
            if let own = item.naturalValue {
                guard own < UInt64(index) else {
                    return fail("key \(key) has a tag of this action or a later one")
                }
                tag = .own(own)
            } else if let parts = item.arrayValue, parts.count == 2,
                let change = parts[0].bytesValue.flatMap(ChangeID.init(bytes:)),
                let index = parts[1].naturalValue
            {
                tag = .other(change, index)
            } else {
                return fail("key \(key) has a malformed tag")
            }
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
        guard let size = size?.naturalValue else {
            return fail("its size is missing or malformed")
        }
        guard let inline else { return .content(hash: hash, size: size, inline: nil) }
        guard let bytes = inline.bytesValue, UInt64(bytes.count) == size,
            ContentHash(of: bytes) == hash
        else { return fail("its inline content doesn't match its hash and size") }
        return .content(hash: hash, size: size, inline: bytes)
    }
}
