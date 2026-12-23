import Foundation
import GraphEncryption
import GraphLog
import GraphStore
@testable import GraphLogStore

// Does what each line of standard input says, a JSON object, and answers with
// one line. See drivers.py.

struct Command: Decodable {
    var id: String?
    var open: String?
    var create: Bool?
    var mode: String?
    var graph: String?
    var itemCap: Int?
    var fullLog: Bool?
    /// Shares the graph with programs that find out the machine by themselves.
    var thisMachine: Bool?
    var now: Int64?
    var receive: String?
    var start: UInt64?
    var operations: [String]?
    var head: UInt64?
    var retry: Bool?
    var rebuild: Bool?
    var edit: [Edit]?
    var isImport: Bool?
    var verdicts: [String]?
}

struct Edit: Decodable {
    var kind: String
    var nodes: [String]
    var text: String?
    var size: Int?
    var created: [Int64]?
}

final class Clock: @unchecked Sendable {
    // Commands run one after another.
    var now: Int64 = 0
}

let clock = Clock()
var stores: [String: LogStore] = [:]

func bytes(_ hex: String) -> Data {
    var data = Data(capacity: hex.utf8.count / 2)
    var high: UInt8?
    for c in hex.utf8 {
        let digit = c < 58 ? c - 48 : c - 87
        if let h = high { data.append(h << 4 | digit); high = nil } else { high = digit }
    }
    return data
}

func name(_ verdict: OperationVerdict) -> String {
    switch verdict {
    case .valid: "valid"
    case .waits: "waits"
    case .invalid: "invalid"
    default: "no-identity"
    }
}

@MainActor func run(_ command: Command) async throws -> String {
    if let now = command.now { clock.now = now }
    if let list = command.verdicts {
        return try list.map { name(try LogOperation.read(ByteSource(bytes($0)))) }
            .joined(separator: " ")
    }
    guard let id = command.id else { return "ok" }
    if let path = command.open {
        var options = LogStore.Options(now: { clock.now })
        if command.thisMachine != true {
            options = LogStore.Options(
                now: { clock.now }, machineID: { Data(repeating: 7, count: 16) })
        }
        if let cap = command.itemCap { options.itemCap = cap }
        let directory = URL(filePath: path)
        stores[id] = command.create == true
            ? try LogStore.create(
                at: directory, mode: LogStore.Mode(rawValue: command.mode ?? "synced")!,
                graph: GraphID(hex: command.graph!)!, keepsFullLog: command.fullLog ?? true,
                options: options)
            : try LogStore(at: directory, options: options)
        return "ok"
    }
    let store = stores[id]!
    var answer = "ok"
    if let device = command.receive {
        let device = DeviceID(hex: device)!
        if let head = command.head { try await store.setHead(head, of: device) }
        if let operations = command.operations, !operations.isEmpty, let start = command.start {
            let list = operations.map(bytes)
            let segment = LogSegment.encode(
                graph: try await store.graphID(), device: device, start: start, operations: list)
            let verdict = try await store.receive(
                segment: ByteSource(segment), of: device,
                seqs: start...(start + UInt64(list.count) - 1))
            answer = verdict == .valid ? "ok" : "segment \(verdict)"
        }
    }
    if let edits = command.edit {
        try await store.write(isImport: command.isImport ?? false) { change in
            for edit in edits {
                let nodes = edit.nodes.map { NodeID($0)! }
                func edge() -> LogEdge {
                    LogEdge(source: nodes[0], label: nodes[1], sink: nodes[2])
                }
                switch edit.kind {
                case "insert": try change.insertEdge(edge())
                case "remove": try change.removeEdge(edge())
                case "delete": try change.deleteNode(nodes[0])
                case "add":
                    let created = edit.created.map { HLC(wall: $0[0], counter: UInt32($0[1])) }
                    try change.addNode(nodes[0], created: created)
                case "set": try change.setData(.inline(Data(edit.text!.utf8)), of: nodes[0])
                case "fill":
                    let data = Data(repeating: 65, count: edit.size!)
                    try change.setData(.inline(data), of: nodes[0])
                default: try change.setData(.deleted, of: nodes[0])
                }
            }
        }
    }
    if command.retry == true {
        answer = try await store.applyWaitingChanges().map { "due \($0)" } ?? "ok"
    }
    if command.rebuild == true { try await store.rebuildFromLog() }
    return answer
}

while let line = readLine() {
    do {
        let answer = try await run(JSONDecoder().decode(Command.self, from: Data(line.utf8)))
        print(answer)
    } catch {
        print("error \(error)".replacing("\n", with: " "))
    }
    fflush(stdout)
}
