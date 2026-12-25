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
    /// the operation. `fileModified` is the wall time at which the file or
    /// folder that the node is imported from was modified. It counts for
    /// nothing. Both can be before 1970.
    case addNode(NodeID, created: HLC?, fileModified: Int64? = nil)
    case removeNode(NodeID, removed: [ActionTag])
    case setData(NodeID, DataContent, replaces: [ActionTag])
}

/// One change of a device, as the log of the design to build has it
/// (docs/storage-sync-next/operations.md, format version 1).
public struct LogOperation: Hashable, Sendable {
    public static let formatVersion: UInt64 = 1

    /// Who wrote it, only to be shown.
    public var device: DeviceID
    /// The change that the same database wrote before this one, by which a
    /// loss is noticed.
    public var previous: ChangeID?
    public var timestamp: HLC
    /// Whether this is an import of node files, whose timestamp counts for no
    /// node's times.
    public var isImport: Bool
    public var random: ChangeRandom
    /// The program that wrote it and its version, to find a faulty one's changes.
    public var program: String
    /// How far the writer's local time was ahead of UTC, in minutes, only to show
    /// the change's time.
    public var zone: Int
    public var actions: [LogAction]

    public init(
        device: DeviceID, previous: ChangeID? = nil, timestamp: HLC, isImport: Bool = false,
        random: ChangeRandom = .random(), program: String, zone: Int, actions: [LogAction]
    ) {
        self.device = device
        self.previous = previous
        self.timestamp = timestamp
        self.isImport = isImport
        self.random = random
        self.program = program
        self.zone = zone
        self.actions = actions
    }
}

// MARK: Encoding

/// A change that a writer refuses to write.
public enum OperationLimitError: Error, Equatable, CustomStringConvertible, LocalizedError {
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

    public var errorDescription: String? { description }
}

extension LogOperation {
    /// Longer bytes are no operation (**permanent**). A segment adds at most 61
    /// bytes around one, so one that fits at some position fits at every other.
    static let maximumSize = LogSegment.maximumSize - 61
    /// The largest operation that a writer writes: 512 MiB. Readers accept
    /// larger ones.
    public static let maximumWrittenSize = 512 * 1_024 * 1_024
    /// Writers tell the user about a change that is larger than 64 MiB.
    public static let warningSize = 64 * 1_024 * 1_024

    /// The deterministic encoding.
    public func encoded() throws(OperationLimitError) -> Data {
        let around = OperationHeader(
            device: device, previous: previous, timestamp: timestamp, isImport: isImport,
            random: random, program: program, zone: zone, actionCount: actions.count
        ).encodedAroundActions
        var out = around.before + around.count
        for action in actions { out.append(try action.encoded().encoding) }
        out.append(around.after)
        guard out.count <= Self.maximumWrittenSize else {
            throw .changeTooLarge(size: out.count)
        }
        return out
    }
}

extension LogAction {
    /// The encoding of the action, which fits within the item cap.
    package func encoded() throws(OperationLimitError) -> (item: CBOR, encoding: Data) {
        let item = cbor
        let encoding = item.encoded()
        guard encoding.count <= ItemReader.itemCap else {
            throw .actionTooLarge(size: encoding.count)
        }
        return (item, encoding)
    }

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
        case .addNode(let id, let created, let fileModified):
            var fields: [UInt64: CBOR] = [0: .unsigned(3), 1: node(id)]
            fields[5] = created.map {
                .array([.integer($0.wall), .unsigned(UInt64($0.counter))])
            }
            fields[6] = fileModified.map(CBOR.integer)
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
