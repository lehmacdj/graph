import Foundation
import GraphEncryption
import GraphStore

/// A node id: 12 base62 characters. Its text is ASCII, so `==` compares it
/// exactly.
public struct NodeID: Hashable, Sendable, CustomStringConvertible {
    public let text: String

    public init?(_ text: String) {
        guard NID.isValid(text) else { return nil }
        self.text = text
    }

    public static let origin = NodeID(NID.origin)!
    public var description: String { text }
}

/// An edge. Its label is a node too.
public struct LogEdge: Hashable, Sendable {
    public var source: NodeID
    public var label: NodeID
    public var sink: NodeID

    public init(source: NodeID, label: NodeID, sink: NodeID) {
        self.source = source
        self.label = label
        self.sink = sink
    }
}

/// What a data version holds.
public enum DataContent: Hashable, Sendable {
    case deleted
    /// Content named by its hash. `inline` is the content itself when it
    /// travels in the operation.
    case content(hash: ContentHash, size: UInt64, inline: Data?)

    /// Content that travels in the operation.
    public static func inline(_ content: Data) -> DataContent {
        .content(hash: ContentHash(of: content), size: UInt64(content.count), inline: content)
    }
}

/// One entry of an operation. Lists of tags are encoded in order, each tag
/// once, whatever their order here.
public enum LogAction: Hashable, Sendable {
    case addEdge(LogEdge)
    case removeEdge(LogEdge, removed: [ActionTag])
    /// `created` is the node's creation time, for a node that is older than
    /// the operation.
    case addNode(NodeID, created: HLC?)
    case removeNode(NodeID, removed: [ActionTag])
    case setData(NodeID, DataContent, replaces: [ActionTag])
}

/// One change of a device, as the log of the design to build has it
/// (docs/storage-sync-next/operations.md, format version 1). The prototype's
/// `GraphOperation` is another format.
public struct LogOperation: Hashable, Sendable {
    public static let formatVersion: UInt64 = 1

    public var id: OperationID
    public var timestamp: HLC
    /// Whether this is an import of node files, whose timestamp counts for no
    /// node's times.
    public var isImport: Bool
    public var actions: [LogAction]

    public init(
        id: OperationID, timestamp: HLC, isImport: Bool = false, actions: [LogAction]
    ) {
        self.id = id
        self.timestamp = timestamp
        self.isImport = isImport
        self.actions = actions
    }
}

// MARK: Encoding

/// A change that a writer refuses to write.
public enum OperationLimitError: Error, Equatable, CustomStringConvertible {
    /// An action that can't be divided is over the item cap.
    case actionTooLarge(size: Int)
    case changeTooLarge(size: Int)

    public var description: String {
        switch self {
        case .actionTooLarge(let size):
            "One action of this change takes \(size) bytes, and an action can take at most "
                + "\(ItemReader.itemCap) (action-too-large)"
        case .changeTooLarge(let size):
            "This change takes \(size) bytes, and a change can take at most "
                + "\(LogOperation.maximumWrittenSize); make it in several steps "
                + "(change-too-large)"
        }
    }
}

extension LogOperation {
    /// The largest operation that a writer writes: 512 MiB. Readers accept
    /// larger ones.
    public static let maximumWrittenSize = 512 * 1_024 * 1_024

    /// The deterministic encoding.
    public func encoded() throws(OperationLimitError) -> Data {
        var out: [UInt8] = []
        CBOR.appendHead(major: 5, argument: isImport ? 7 : 6, to: &out)
        func field(_ key: UInt64, _ value: CBOR) {
            CBOR.unsigned(key).encode(into: &out)
            value.encode(into: &out)
        }
        field(0, .unsigned(Self.formatVersion))
        field(1, .bytes(id.device.bytes))
        field(2, .unsigned(id.seq))
        field(3, .unsigned(timestamp.wall))
        field(4, .unsigned(UInt64(timestamp.counter)))
        CBOR.unsigned(5).encode(into: &out)
        CBOR.appendHead(major: 4, argument: UInt64(actions.count), to: &out)
        for action in actions {
            let start = out.count
            action.cbor.encode(into: &out)
            guard out.count - start <= ItemReader.itemCap else {
                throw .actionTooLarge(size: out.count - start)
            }
        }
        if isImport { field(6, .true) }
        guard out.count <= Self.maximumWrittenSize else {
            throw .changeTooLarge(size: out.count)
        }
        return Data(out)
    }
}

extension LogAction {
    var cbor: CBOR {
        func node(_ id: NodeID) -> CBOR { .text(id.text) }
        func list(_ tags: [ActionTag]) -> CBOR { .array(Set(tags).sorted().map(\.cbor)) }
        func edge(_ kind: UInt64, _ edge: LogEdge) -> [UInt64: CBOR] {
            [0: .unsigned(kind), 1: node(edge.source), 2: node(edge.label), 3: node(edge.sink)]
        }
        switch self {
        case .addEdge(let added):
            return .map(edge(1, added))
        case .removeEdge(let removedEdge, let removed):
            return .map(edge(2, removedEdge).merging([4: list(removed)]) { $1 })
        case .addNode(let id, let created):
            var fields: [UInt64: CBOR] = [0: .unsigned(3), 1: node(id)]
            if let created {
                fields[5] = .array([.unsigned(created.wall), .unsigned(UInt64(created.counter))])
            }
            return .map(fields)
        case .removeNode(let id, let removed):
            return .map([0: .unsigned(4), 1: node(id), 4: list(removed)])
        case .setData(let id, let content, let replaces):
            var fields: [UInt64: CBOR] = [
                0: .unsigned(5), 1: node(id), 2: .null, 5: list(replaces),
            ]
            if case .content(let hash, let size, let inline) = content {
                fields[2] = .bytes(hash.bytes)
                fields[3] = .unsigned(size)
                fields[4] = inline.map(CBOR.bytes)
            }
            return .map(fields)
        }
    }

    /// The same change as actions that fit within the item cap: a removal whose
    /// list is too long becomes several removals of disjoint runs of its tags.
    /// Divide actions before counting on their indexes in the operation.
    public func divided() -> [LogAction] { divided(itemCap: ItemReader.itemCap) }

    func divided(itemCap: Int) -> [LogAction] {
        let tags: [ActionTag]
        let removal: ([ActionTag]) -> LogAction
        switch self {
        case .removeEdge(let edge, let removed):
            tags = removed
            removal = { .removeEdge(edge, removed: $0) }
        case .removeNode(let id, let removed):
            tags = removed
            removal = { .removeNode(id, removed: $0) }
        case .addEdge, .addNode, .setData:
            return [self]
        }
        // An empty list has a head of 1 byte, and no list's is over 5.
        let room = itemCap - (removal([]).cbor.encoded().count + 4)
        var runs: [[ActionTag]] = [[]]
        var size = 0
        for tag in Set(tags).sorted() {
            let tagSize = tag.cbor.encoded().count
            if size + tagSize > room, !runs[runs.count - 1].isEmpty {
                runs.append([])
                size = 0
            }
            runs[runs.count - 1].append(tag)
            size += tagSize
        }
        return runs.map(removal)
    }
}

extension ActionTag {
    fileprivate var cbor: CBOR { .array([.bytes(device.bytes), .unsigned(seq), .unsigned(index)]) }
}
