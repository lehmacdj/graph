#if os(macOS)
import Foundation
import GraphEncryption
import GraphLog
import Testing
@testable import GraphLogStore

/// Makes the same random edits with `ge` and with `GraphEditor`, on two copies
/// of a graph, and compares the graphs, and what each program reads in a graph
/// that both have written. It runs only if `GE` is the path of a `ge` (and
/// outside of a sandbox): `GE=$(cd ../../cli && stack exec which ge) swift test
/// --filter CompareWithGe`. With `GRAPHS_TO_KEEP`, it leaves its graphs in that
/// directory, those of each seed in one of their own.
@Suite(.enabled(
    if: ProcessInfo.processInfo.environment["GE"] != nil,
    "GE doesn't name a ge (see GraphKit's README)"))
struct CompareWithGeTests {
    /// `GE_SEEDS` asks for more than usual.
    private static let seeds = ProcessInfo.processInfo.environment["GE_SEEDS"].flatMap(UInt64.init) ?? 4

    @Test(arguments: 1...seeds) func sameEditsMakeTheSameGraph(seed: UInt64) async throws {
        let comparison = try await Comparison(seed: seed)
        for _ in 1...150 {
            try await comparison.step()
            if comparison.hasFailed { return }
        }
        try await comparison.rebuild()
        print("seed \(seed): \(comparison.counts.sorted { $0.key < $1.key })")
    }
}

/// Runs `ge` on the graph at `directory`.
private func ge(
    _ command: String, _ directory: URL, creating: Bool = false
) throws -> (output: String, succeeded: Bool) {
    let environment = ProcessInfo.processInfo.environment
    let process = Process()
    process.executableURL = URL(filePath: environment["GE"]!)
    process.arguments = (creating ? ["--new", "--sqlite"] : []) + [directory.path, "-e", command]
    process.environment = environment.merging([
        "XDG_DATA_HOME": directory.deletingLastPathComponent().appending(path: "xdg").path
    ]) { $1 }
    process.standardInput = FileHandle.nullDevice
    let pipe = Pipe()
    process.standardOutput = pipe
    process.standardError = pipe
    try process.run()
    let output = try pipe.fileHandleForReading.readToEnd() ?? Data()
    process.waitUntilExit()
    return (String(decoding: output, as: UTF8.self), process.terminationStatus == 0)
}

/// Repeats its choices for the same seed (SplitMix64).
private struct Seeded: RandomNumberGenerator {
    var state: UInt64

    mutating func next() -> UInt64 {
        state &+= 0x9e37_79b9_7f4a_7c15
        var z = state
        z = (z ^ (z >> 30)) &* 0xbf58_476d_1ce4_e5b9
        z = (z ^ (z >> 27)) &* 0x94d0_49bb_1331_11eb
        return z ^ (z >> 31)
    }
}

private enum Edit {
    case insertEdge(NodeID, LabelChoice, NodeID)
    /// With the label of each edge to remove: those of twins.
    case removeEdge(NodeID, GraphLabel.Identity, [NodeID], NodeID)
    case tag(String, NodeID)
    case setInFavorites(NodeID, of: NodeID, Bool)
    /// To the content of another node.
    case copyData(NodeID, to: NodeID)
    case deleteData(NodeID)
    case deleteNode(NodeID)
    /// Gives the versions of data in conflict nodes of their own.
    case split(NodeID)

    var name: String { String("\(self)".prefix { $0 != "(" }) }

    func map(_ f: (NodeID) -> NodeID) -> Edit {
        switch self {
        case .insertEdge(let source, .node(let label), let sink):
            .insertEdge(f(source), .node(f(label)), f(sink))
        case .insertEdge(let source, let text, let sink): .insertEdge(f(source), text, f(sink))
        case .removeEdge(let source, let identity, let labels, let sink):
            .removeEdge(
                f(source), { if case .node(let label) = identity { .node(f(label)) } else { identity } }(),
                labels.map(f), f(sink))
        case .tag(let tag, let node): .tag(tag, f(node))
        case .setInFavorites(let node, let parent, let included):
            .setInFavorites(f(node), of: f(parent), included)
        case .copyData(let source, let target): .copyData(f(source), to: f(target))
        case .deleteData(let node): .deleteData(f(node))
        case .deleteNode(let node): .deleteNode(f(node))
        case .split(let node): .split(f(node))
        }
    }

    var commands: [String] {
        switch self {
        case .insertEdge(let source, .text(let text), let sink):
            ["at @\(source) mk \"\(text)\"/@\(sink)"]
        case .insertEdge(let source, .node(let label), let sink):
            ["at @\(source) mk *@\(label)/@\(sink)"]
        case .removeEdge(let source, _, let labels, let sink):
            labels.map { "at @\(source) rm *@\($0)/@\(sink)" }
        case .tag(let tag, let node): ["tag #\"\(tag)\" @\(node)"]
        case .setInFavorites(let node, let parent, let included):
            [
                "at @\(parent) \(included ? "mk" : "rm") "
                    + "*@\(SystemNodes.favorites)/*@\(SystemNodes.member)/@\(node)"
            ]
        case .copyData(let source, let target): ["at @\(target) sd @\(source)"]
        case .deleteData(let node): ["at @\(node) sd ^deleted"]
        case .deleteNode(let node): ["rmnf @\(node)"]
        case .split(let node): ["at @\(node) split"]
        }
    }

    func apply(to graph: GraphEditor) throws {
        switch self {
        case .insertEdge(let source, let label, let sink):
            try graph.insertEdge(from: source, label, to: sink)
        case .removeEdge(let source, let identity, _, let sink):
            try graph.removeEdge(from: source, identity, to: sink)
        case .tag(let tag, let node): try graph.addTag(tag, to: node)
        case .setInFavorites(let node, let parent, let included):
            try graph.set(node, of: parent, inList: SystemNodes.favorites, included: included)
        case .copyData(let source, let target):
            guard case .content(let hash, let size, let inline) = try graph.change.data(of: source)
            else { return }
            try graph.setData(.content(hash: hash, size: size, inline: inline), of: target)
        case .deleteData(let node): try graph.setData(.deleted, of: node)
        case .deleteNode(let node): try graph.deleteNode(node)
        case .split(let node):
            try graph.split(node, replacing: try graph.reader.tables.seenVersions(node))
        }
    }
}

/// What a graph holds, but for times and tags.
private struct Contents: Equatable {
    var nodes: Set<NodeID>
    var edges: Set<LogEdge>
    var data: [NodeID: Set<ContentHash?>]

    init(_ store: LogStore) async throws {
        nodes = Set(try await store.nodes())
        edges = []
        data = [:]
        for node in nodes {
            edges.formUnion(try await store.edges(.source, node))
            data[node] = Set(try await store.dataVersions(of: node).map(\.content.hash))
        }
    }

    func map(_ f: (NodeID) -> NodeID) -> Contents {
        var copy = self
        copy.nodes = Set(nodes.map(f))
        copy.edges = Set(edges.map {
            LogEdge(source: f($0.source), label: f($0.label), sink: f($0.sink))
        })
        copy.data = Dictionary(uniqueKeysWithValues: data.map { (f($0.key), $0.value) })
        return copy
    }

    /// Tells apart the nodes that one edit creates.
    func description(of node: NodeID) -> String {
        "\(edges.contains(LabelReader.membership(node))) \(data[node] ?? [])"
    }
}

extension LogStore {
    /// Computes the id of every change, whichever program wrote it.
    /// `ge` has no command that does this for the changes written here.
    fileprivate func expectIDs() throws {
        for row in try db.rows("SELECT n FROM change") {
            let (_, verdict) = try readChange(row.int(0))
            guard case .valid = verdict else {
                Issue.record("a change isn't valid: \(verdict)")
                continue
            }
        }
    }
}

private final class Comparison {
    private static let texts = ["a", "b", "by", "cafe\u{301}", "x y", "Z", "name", "tags", ""]

    private var random: Seeded
    private let scratch: Scratch
    /// Two graphs with the same contents.
    private let stores: [LogStore]
    /// The ids in the second graph of the nodes that edits created, by those
    /// in the first.
    private var inSecond: [NodeID: NodeID] = [:]
    private var log: [String] = []
    private(set) var counts: [String: Int] = [:]
    private(set) var hasFailed = false

    init(seed: UInt64) async throws {
        random = Seeded(state: seed)
        scratch = try Scratch("compare-with-ge-\(seed)")
        let first = scratch.root.appending(path: "first")
        // `ge` makes some of it, with two nodes that are merged, and the rest is made here
        for command in ["mk n0", "mk n1", "mk n2", "mk n3", "mk s0", "mk s1", "mk s2"] {
            let (output, succeeded) = try ge(command, first, creating: command == "mk n0")
            try #require(succeeded, "\(output)")
        }
        let options = LogStore.Options(program: "test")
        let store = try LogStore(at: first, options: options)
        let nodes = try await store.view(of: .origin).outgoing
            .filter { $0.label.isPlain }
            .reduce(into: [:]) { $0[$1.label.shownText!] = $1.node }
        let blob = try store.content(Data(repeating: 65, count: 3_000))
        try await store.edit { graph in
            try graph.setData(.inline(Data("b".utf8)), of: nodes["n0"]!)
            try graph.setData(blob, of: nodes["n1"]!)
            try graph.setData(.inline(Data([0xff])), of: nodes["n2"]!)
            try graph.insertEdge(from: SystemNodes.labels, .text("by"), to: nodes["s0"]!)
            try graph.insertEdge(from: nodes["n3"]!, .text("name"), to: nodes["n0"]!)
        }
        for (a, b) in [("s0", "s1"), ("s1", "s2")] {
            let (output, _) = try ge("mg @\(nodes[a]!) @\(nodes[b]!)", first)
            log.append(output)
        }
        let second = scratch.root.appending(path: "second")
        try FileManager.default.createDirectory(at: second, withIntermediateDirectories: true)
        try await store.run(
            "VACUUM INTO '\(second.appending(path: LogStore.databaseFileName).path)'")
        try FileManager.default.copyItem(
            at: first.appending(path: "blobs"), to: second.appending(path: "blobs"))
        let copy = try LogStore(at: second, options: options)
        try await copy.run("PRAGMA journal_mode = WAL")
        stores = [store, copy]
    }

    private func fail(_ message: String) {
        hasFailed = true
        Issue.record("\(message)\n\(log.suffix(12).joined(separator: "\n"))")
    }

    /// Lets `ge` make edits that `GraphEditor` hasn't, and then makes the
    /// tables of both graphs again from their logs.
    func rebuild() async throws {
        let nodes = try await stores[0].nodes().subtracting(SystemNodes.fixedIDs)
            .sorted { $0.text < $1.text }
        func any() -> String { "@\(nodes.randomElement(using: &random)!)" }
        for command in [
            "mg --yes \(any()) \(any())", "at \(any()) rn a c", "at \(any()) dd a",
            "at \(any()) cp * \(any())", "at \(any()) mv * \(any())",
            "at \(any()) swd \(any())", "at \(any()) describe d", "mg --yes \(any()) \(any())",
        ] {
            let (output, _) = try ge(command, stores[0].directory)
            log.append("ge in 0: \(command)\n  \(output)")
        }
        for store in stores {
            try await store.expectIDs()
            try await store.expectRebuilds()
        }
    }

    /// Puts data in conflict in both graphs, as another device would.
    private func writeConcurrently() async throws {
        let nodes = try await stores[0].nodes().filter { !SystemNodes.fixedIDs.contains($0) }
        let node = nodes.sorted { $0.text < $1.text }.randomElement(using: &random)!
        let content = Bool.random(using: &random)
            ? DataContent.inline(Data(["a", "b", "x y"].randomElement(using: &random)!.utf8)) : .deleted
        log.append("in both: \(content) to @\(node), replacing nothing")
        for (store, node) in zip(stores, [node, inSecond[node] ?? node]) {
            // a change writes no data that the node has already
            _ = try await store.write { try $0.setData(content, of: node, replacing: SeenVersions(tags: [])) }
        }
    }

    /// One edit, by one program in one graph and by the other in the other.
    func step() async throws {
        if Int.random(in: 0..<8, using: &random) == 0 { try await writeConcurrently() }
        guard let edit = try await chooseEdit() else { return }
        let before = try await Contents(stores[0])
        let withGe = Int.random(in: 0...1, using: &random)
        let edits = [edit, edit.map { inSecond[$0] ?? $0 }]

        var output = ""
        var succeeded = true
        for command in edits[withGe].commands where succeeded {
            let result = try ge(command, stores[withGe].directory)
            log.append("ge in \(withGe): \(command)")
            output += result.output
            succeeded = result.succeeded
        }
        var refusal: GraphEditError?
        do {
            let edit = edits[1 - withGe]
            try await stores[1 - withGe].edit { try edit.apply(to: $0) }
        } catch let error as GraphEditError {
            refusal = error
        }
        counts["\(edit.name)\(refusal == nil ? "" : " refused")", default: 0] += 1
        log.append("  \(output.trimmingCharacters(in: .newlines)) | \(refusal?.description ?? "")")
        if succeeded != (refusal == nil) { return fail("only one of them refused") }
        // `ge` looks for the label first
        if let refusal, refusal != .plainLabelsByPath {
            let code = refusal.description.split(separator: "(").last!.dropLast()
            let isKnown = code != "system-node" || output.contains("cannot delete a system node")
            if !isKnown || code != "system-node" && !output.contains("(\(code)") { fail("refused with another code than \(code)") }
        }

        // `ge` does this whenever it opens a graph
        for store in stores { try await store.ensureSystemNodes() }

        // the nodes that it created have other ids in each graph
        let after = [try await Contents(stores[0]), try await Contents(stores[1])]
        let known = Set(before.nodes.map { inSecond[$0] ?? $0 })
        let new = [after[0].nodes.subtracting(before.nodes), after[1].nodes.subtracting(known)]
        for node in new[0] {
            inSecond[node] = new[1].first {
                after[1].description(of: $0) == after[0].description(of: node)
            }
        }
        if after[0].map({ inSecond[$0] ?? $0 }) != after[1] {
            let first = after[0].map { inSecond[$0] ?? $0 }
            return fail(
                """
                the graphs differ: only in the first \(first.nodes.subtracting(after[1].nodes)) \
                \(first.edges.subtracting(after[1].edges)), only in the second \
                \(after[1].nodes.subtracting(first.nodes)) \
                \(after[1].edges.subtracting(first.edges)), data \
                \(first.data.filter { after[1].data[$0.key] != $0.value }) \
                \(after[1].data.filter { first.data[$0.key] != $0.value })
                """)
        }
        for index in 0...1 { try await compareListings(index, after[index].nodes) }
        if Int.random(in: 0..<5, using: &random) == 0 { try await compareUnreached(after[0].nodes) }
    }

    /// What `gc` lists in the first graph, against what a removal here asks about.
    private func compareUnreached(_ nodes: Set<NodeID>) async throws {
        let store = stores[0]
        let output = try ge("gc", store.directory).output
        let listed = Set(output.matches(of: /@([0-9A-Za-z]{12})/).map { NodeID(String($0.1))! })
        let unreached = try await store.write { [blobs = store.blobs] change in
            let reader = change.labelReader(blobs)
            return try nodes.filter(reader.isUnreached)
        }
        if listed != unreached { fail("gc lists\n\(output)\nand not \(unreached)") }
        counts["gc of \(unreached.isEmpty ? "none" : "some")", default: 0] += 1
    }

    /// What `ls` lists of a node, against the edges and the order here.
    private func compareListings(_ index: Int, _ nodes: Set<NodeID>) async throws {
        let store = stores[index]
        let node = nodes.sorted { $0.text < $1.text }.randomElement(using: &random)!
        let view = try await store.view(of: node)
        if view.isReappearedStub || view.outgoing.contains(where: { $0.label.id == SystemNodes.mergedInto }) {
            return
        }
        let output = try ge("at @\(node) ls", store.directory).output
        // the id of the target is the only blue one
        let listed = output.matches(of: /\u{1b}\[0;34m@([0-9A-Za-z]{12})/).map { NodeID(String($0.1))! }
        // plain labels that are written alike have one line, which is by its
        // id if the bare text would mean a label of the index
        let indexed = view.outgoing.reduce(into: Set<GraphLabel.Text>()) {
            if case .other(_, let keys) = $1.label.kind { $0.formUnion(keys) }
        }
        func written(_ label: GraphLabel) -> String {
            guard label.isPlain, let text = label.shownText, !indexed.contains(.known(text))
            else { return label.id.text }
            return "\"\(text)\""
        }
        // the order of the lines with one text is not compared
        let groups = Dictionary(grouping: view.outgoing) { $0.label.shownText ?? $0.label.id.text }
            .values.sorted { GraphLabel.isListed($0[0].label, before: $1[0].label) }
        var rest = listed[...]
        for group in groups {
            let lines = Set(group.map { [written($0.label), $0.node.text] }).map { $0[1] }.sorted()
            guard rest.prefix(lines.count).map(\.text).sorted() == lines else {
                return fail("ls of @\(node) in \(index) lists\n\(output)\nand not \(groups)")
            }
            rest = rest.dropFirst(lines.count)
        }
        if !rest.isEmpty { fail("ls of @\(node) lists more: \(output)") }
        counts["listings", default: 0] += 1
    }

    /// The labels in the first graph, or nil if the first of its plain labels
    /// is another one in the second, where they can have another order.
    private func labels(withText text: String) async throws -> LabelsFound? {
        let store = stores[0]
        let labels = try await store.write { [blobs = store.blobs] change in
            try change.labelReader(blobs).labels(withText: text)
        }
        let inSecond = labels.plain.map { inSecond[$0] ?? $0 }
        return inSecond == inSecond.sorted { $0.text < $1.text } ? labels : nil
    }

    /// An edit of the first graph, or none if the chosen one means something
    /// else in `ge`.
    private func chooseEdit() async throws -> Edit? {
        let store = stores[0]
        let all = try await store.nodes().sorted { $0.text < $1.text }
        var stubs: Set<NodeID> = []
        for node in all
        where try await store.edges(.source, node).contains(where: { $0.label == SystemNodes.mergedInto }) {
            stubs.insert(node)
        }
        // the id of a stub in a path means the survivor, but for a label
        let own = all.filter { !stubs.contains($0) && !SystemNodes.fixedIDs.contains($0) }
        let fixed = all.filter { SystemNodes.fixedIDs.contains($0) }
        func anyNode() -> NodeID {
            (Int.random(in: 0..<8, using: &random) == 0 ? fixed : own).randomElement(using: &random)!
        }
        for node in own {
            guard case .conflict(let versions) = try await store.data(of: node),
                Set(versions.compactMap(\.content.hash)).count > 1,
                // refused for plain labels
                Int.random(in: 0..<(try await store.label(node).isPlain ? 40 : 4), using: &random) == 0
            else { continue }
            return .split(node)
        }
        switch Int.random(in: 0..<20, using: &random) {
        case 0..<8:
            let source = Int.random(in: 0..<6, using: &random) == 0 ? SystemNodes.labels : anyNode()
            let sink = anyNode()
            // what is there already `mk` leaves as it is, and tags have a command of their own
            let choice: LabelChoice
            var found: Set<NodeID>
            if Int.random(in: 0..<3, using: &random) > 0 {
                let text = Self.texts.randomElement(using: &random)!
                choice = .text(text)
                guard let labels = try await labels(withText: text) else { return nil }
                found = Set(labels.plain + labels.indexed)
            } else {
                let label = all.randomElement(using: &random)!
                if label == SystemNodes.mergedInto { return nil }
                choice = .node(label)
                found = [label]
            }
            found.formIntersection(
                try await store.edges(.source, source).filter { $0.sink == sink }.map(\.label))
            return source == SystemNodes.tags || !found.isEmpty ? nil : .insertEdge(source, choice, sink)
        case 8..<12:
            let view = try await store.view(of: anyNode())
            guard let edge = view.outgoing.sorted(by: { ($0.label.id.text, $0.node.text) < ($1.label.id.text, $1.node.text) })
                .randomElement(using: &random), !stubs.contains(edge.node)
            else { return nil }
            let twins = view.outgoing
                .filter { $0.node == edge.node && $0.label.identity == edge.label.identity }
                .map(\.label.id).sorted { $0.text < $1.text }
            return .removeEdge(view.node, edge.label.identity, twins, edge.node)
        case 12..<14:
            let tag = ["t1", "t2"].randomElement(using: &random)!
            let node = anyNode()
            guard let labels = try await labels(withText: tag) else { return nil }
            // the first of several nodes that are the tag, as for labels
            let tags = Set(
                try await store.edges(.source, SystemNodes.tags)
                    .filter { (labels.plain + labels.indexed).contains($0.label) }.map(\.sink))
            let first = tags.min { $0.text < $1.text }
            let firstInSecond = tags.min {
                (inSecond[$0] ?? $0).text < (inSecond[$1] ?? $1).text
            }
            return first == firstInSecond ? .tag(tag, node) : nil
        case 14..<16:
            let (parent, node) = (anyNode(), anyNode())
            let lists = try await store.edges(.source, parent)
                .filter { $0.label == SystemNodes.favorites }.map(\.sink)
            guard lists.count <= 1 else { return nil }
            var isIn = false
            if let list = lists.first {
                isIn = try await store.edges(.source, list)
                    .contains(LogEdge(source: list, label: SystemNodes.member, sink: node))
            }
            return .setInFavorites(node, of: parent, !isIn)
        case 16..<18:
            let (source, target) = (anyNode(), anyNode())
            guard case .content = try await store.data(of: source), source != target
            else { return nil }
            return .copyData(source, to: target)
        case 18: return .deleteData(anyNode())
        default: return .deleteNode(anyNode())
        }
    }
}
#endif
