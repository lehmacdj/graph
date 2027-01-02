import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

@Suite struct GraphEditorTests {
    let scratch: Scratch
    let store: LogStore

    init() async throws {
        scratch = try Scratch()
        store = try scratch.store("g")
        try await store.ensureSystemNodes()
    }

    /// The texts that the node's outgoing edges are shown by, with their sinks.
    private func outgoing(_ node: NodeID) async throws -> Set<String> {
        Set(try await store.view(of: node).outgoing.map {
            "\($0.label.shownText ?? "*@\($0.label.id)") \($0.node)"
        })
    }

    private func plainLabels(_ text: String) async throws -> [NodeID] {
        try await store.write { [blobs = store.blobs] change in
            try change.labelReader(blobs).labels(withText: text).plain
        }
    }

    /// A view has the times of the nodes around it, as each of them has it.
    @Test func timesOfNeighbors() async throws {
        try await store.edit { graph in
            for sink in 2...4 { try graph.insertEdge(from: node(1), .text("a"), to: node(sink)) }
            try graph.insertEdge(from: node(1), .text("b"), to: node(2))
            try graph.insertEdge(from: node(1), .text("self"), to: node(1))
        }
        scratch.advance(1_000)
        try await store.edit { try $0.setData(.inline(Data("x".utf8)), of: node(3)) }
        scratch.advance(1_000)
        try await store.edit { try $0.insertEdge(from: node(5), .text("a"), to: node(1)) }
        let times = try await store.view(of: node(1)).neighborsModified
        #expect(Set(times.keys) == Set((1...5).map(node)))
        for (neighbor, time) in times {
            #expect(try await store.times(of: neighbor).modified == time)
        }
        #expect(Set(times.values).count == 3)
        // a label isn't at an end of its edges
        #expect(try await Set(store.view(of: node(2)).neighborsModified.keys) == [node(1)])
    }

    @Test func nameOfAFile() async throws {
        let video = DataContent.inline(Data("a video".utf8))
        let hash = ContentHash(of: Data("a video".utf8)).hex
        #expect(try await store.nameOfFile(hash) == nil)
        try await store.edit { try $0.setData(video, of: node(2)) }
        try await store.edit { try $0.addTag("films", to: node(2)) }
        #expect(try await store.nameOfFile(hash) == nil)
        try await store.edit { graph in
            for text in ["", "film", "clip"] { try graph.insertEdge(from: node(1), .text(text), to: node(2)) }
        }
        #expect(try await store.nameOfFile(hash) == "clip")
        try await store.edit { try $0.setData(.inline(Data("another".utf8)), of: node(2)) }
        #expect(try await store.nameOfFile(hash) == nil)
    }

    // MARK: System nodes

    @Test func systemNodes() async throws {
        #expect(SystemNodes.fixedIDs.isSubset(of: try await store.nodes()))
        #expect(try await store.ownChanges().count == 1)
        try await store.ensureSystemNodes()
        #expect(try await store.ownChanges().count == 1)
        #expect(try await store.label(SystemNodes.member).shownText == ".")
        #expect(
            try await outgoing(SystemNodes.labels) == [
                "name \(SystemNodes.name)", "description \(SystemNodes.descriptionLabel)",
                "favorites \(SystemNodes.favorites)", "worse \(SystemNodes.worse)",
                "kind-of \(SystemNodes.kindOf)",
            ])
        let labels = SystemNodes.all.filter(\.isLabel).map(\.id)
        let systemEdges = SystemNodes.all.first { $0.name == "system-edges" }!.id
        #expect(try await store.view(of: systemEdges).outgoing.count == labels.count)
        for label in labels {
            #expect(
                try await store.edges(.sink, label).filter { $0.source != SystemNodes.labels }
                    .map(\.source) == [systemEdges])
        }
    }

    @Test func repairsSystemNodesButNotTheirTexts() async throws {
        let tags = SystemNodes.hierarchyLabels["tags"]!
        try await store.write { change in
            for edge in try change.edges(.sink, SystemNodes.tags) { try change.removeEdge(edge) }
            try change.setData(.inline(Data("other".utf8)), of: tags)
        }
        try await store.ensureSystemNodes()
        #expect(try await store.view(of: SystemNodes.tags).incoming.count == 1)
        #expect(try await store.label(tags).shownText == "other")
    }

    @Test func textsOfTheHierarchy() async throws {
        let own = SystemNodes.hierarchyLabels["description"]!
        try await store.edit { try $0.setData(.inline(Data("note".utf8)), of: own) }
        try await store.ensureSystemNodes()
        #expect(try await store.label(SystemNodes.descriptionLabel).shownText == "note")
        #expect(try await plainLabels("note") == [own])
        // the old text is one like any other
        try await store.edit { graph in
            try graph.insertEdge(from: node(1), .text("note"), to: node(2))
            try graph.insertEdge(from: node(1), .text("description"), to: node(3))
        }
        let edges = try await store.edges(.source, node(1))
        #expect(edges.first { $0.sink == node(2) }?.label == SystemNodes.descriptionLabel)
        let new = try await plainLabels("description")
        #expect(edges.first { $0.sink == node(3) }.map { [$0.label] } == new)
        #expect(new != [own])
    }

    @Test func refusesChangesOfSystemNodes() async throws {
        await #expect(throws: GraphEditError.systemNode(SystemNodes.tags)) {
            try await store.edit { try $0.deleteNode(SystemNodes.tags) }
        }
        await #expect(throws: GraphEditError.systemNodeData(.origin)) {
            try await store.edit { try $0.setData(.inline(Data("x".utf8)), of: .origin) }
        }
        await #expect(throws: GraphEditError.plainLabelsByPath) {
            try await store.edit {
                try $0.insertEdge(from: SystemNodes.plainLabels, .text("x"), to: node(1))
            }
        }
        let withData = SystemNodes.all.map(\.id) + SystemNodes.all.compactMap(\.description?.id)
        #expect(withData.contains(NodeID("kRexjxFKjOSg")!))
        for node in withData {
            for content in [.inline(Data("x".utf8)), .deleted] as [DataContent] {
                await #expect(throws: GraphEditError.systemNodeData(node)) {
                    try await store.edit { try $0.setData(content, of: node) }
                }
            }
        }
        // Without that edge, it would be no label any more.
        let label = SystemNodes.hierarchyLabels["tags"]!
        let identity = try await store.label(label).identity
        await #expect(throws: GraphEditError.plainLabelsByPath) {
            try await store.edit {
                try $0.removeEdge(from: SystemNodes.plainLabels, identity, to: label)
            }
        }
    }

    /// An edit refuses these, but another device has written them already. Without its changes
    /// this device would show another graph for good.
    @Test func takesWhatAnEditRefuses() async throws {
        let facts = [
            // a label without a text leads to the tag, and nothing of the index is a plain label
            LogEdge(source: SystemNodes.tags, label: node(2), sink: node(3)),
            LogEdge(source: SystemNodes.plainLabels, label: node(4), sink: node(5)),
            LogEdge(source: SystemNodes.labels, label: node(6), sink: node(7)),
            LogEdge(source: node(8), label: SystemNodes.name, sink: node(8)),
        ]
        let text = DataContent.inline(Data("x".utf8))
        let changes = facts.map { [LogAction.addEdge($0)] }
            + [SystemNodes.tags, .origin].map { [.setData($0, text, replaces: [])] }
        try await store.receive(
            try changes.enumerated().map { try operation(counter: UInt32($0), $1) })
        #expect(try await store.states() == Array(repeating: 3, count: changes.count + 1))
        #expect(try await store.edges().isSuperset(of: facts))
        for node in [SystemNodes.tags, .origin] {
            #expect(try await store.view(of: node).versions.map(\.content).contains(text))
        }
        // they can be looked at, and the graph goes on
        for fact in facts {
            let view = try await store.view(of: fact.source)
            #expect(view.outgoing.contains { $0.node == fact.sink })
        }
        try await store.edit { try $0.addTag("t", to: node(1)) }
    }

    // MARK: Types

    @Test func firstDataGetsItsType() async throws {
        try await store.edit { graph in
            try graph.write("hello", to: node(1))
            try graph.write("https://example.com", to: node(2))
            try graph.write("# T\n- a\n- b", to: node(3))
        }
        // a later change leaves the type as it is
        try await store.edit { try $0.write("https://example.com", to: node(1)) }
        let nodes = Set([1, 2, 3, 4].map { node($0) })
        #expect(
            try await store.types(of: nodes) == [
                node(1): [MediaType("text", "plain")], node(2): [MediaType("text", "uri-list")],
                node(3): [MediaType("text", "markdown")],
            ])
        // each type has one node
        #expect(try await outgoing(SystemNodes.mimeTypes).count == 1)
        #expect(try await plainLabels("plain").count == 1)
        // with its extensions, and what it is a kind of
        let plain = try #require(try await typeNodes(of: node(1)).first)
        let markdown = try #require(try await typeNodes(of: node(3)).first)
        let extensions = try await outgoing(SystemNodes.fileExtensions)
        #expect(
            Set(extensions) == [
                "md \(markdown)", "markdown \(markdown)", "txt \(plain)", "text \(plain)",
                "log \(plain)",
                "uri \(try await typeNodes(of: node(2)).first!)",
            ])
        #expect(try await store.edges(.source, markdown).filter { $0.label == SystemNodes.kindOf }
            .map(\.sink) == [plain])
    }

    private func typeNodes(of node: NodeID) async throws -> [NodeID] {
        try await store.edges(.sink, node).filter { $0.label == SystemNodes.member }.map(\.source)
    }

    @Test func usesTheTypeThatIsNoVariant() async throws {
        let (text, variant, plain) = (node(5), node(6), node(7))
        try await store.edit { graph in
            try graph.insertEdge(from: SystemNodes.mimeTypes, .text("text"), to: text)
            try graph.insertEdge(from: text, .text("plain"), to: variant)
            try graph.insertEdge(from: text, .text("plain"), to: plain)
            try graph.insertEdge(from: variant, .node(SystemNodes.kindOf), to: plain)
            // one that is a kind of it only through another type
            try graph.insertEdge(from: text, .text("plain"), to: node(3))
            try graph.insertEdge(from: node(3), .node(SystemNodes.kindOf), to: node(4))
            try graph.insertEdge(from: node(4), .node(SystemNodes.kindOf), to: plain)
            try graph.write("hello", to: node(1))
        }
        #expect(try await typeNodes(of: node(1)) == [plain])
        // what the user removed isn't put back
        #expect(try await outgoing(SystemNodes.fileExtensions).isEmpty)
        // a type may have only an extension
        try await store.edit { graph in
            try graph.insertEdge(from: SystemNodes.fileExtensions, .text("mine"), to: node(8))
            try graph.insertEdge(from: node(8), .node(SystemNodes.member), to: node(2))
            try graph.write("hello", to: node(2))
        }
        #expect(try await typeNodes(of: node(2)) == [node(8)])
    }

    /// Its database goes with the directory, but a file would go to the graph that is at
    /// the path now, so nothing is written until the directory is back.
    @Test func directoryMovedAway() async throws {
        let (old, away) = (store.directory, scratch.root.appending(path: "away"))
        let change = try operation([.addNode(node(5), created: nil)])
        let text = String(repeating: "a", count: 3_072)
        func expectRefusals(
            of text: String, _ location: SourceLocation = #_sourceLocation
        ) async throws {
            await #expect(sourceLocation: location) {
                try await store.edit { try $0.write(text, to: node(1)) }
            } throws: { "\($0)".contains("(graph-moved)") }
            await #expect(sourceLocation: location) {
                try await store.receive([change])
            } throws: { "\($0)".contains("(graph-moved)") }
        }
        try FileManager.default.moveItem(at: old, to: away)
        try await expectRefusals(of: "a")
        let other = try scratch.store("g")
        try await other.ensureSystemNodes()
        try await expectRefusals(of: text)
        #expect(try await store.view(of: node(1)).versions.isEmpty)
        #expect(try await !store.states().contains(ChangeState.pending.rawValue))
        try await other.edit { try $0.write(text, to: node(1)) }

        try FileManager.default.moveItem(at: old, to: scratch.root.appending(path: "other"))
        try FileManager.default.moveItem(at: away, to: old)
        try await store.edit { try $0.write(text, to: node(1)) }
        let hash = try #require(try await store.view(of: node(1)).versions.first?.content.hash)
        #expect(try store.blobs.read(hash) == Data(text.utf8))
    }

    /// The check at the start of an edit wouldn't see it.
    @Test func directoryMovedAwayDuringTheEdit() async throws {
        let (old, away) = (store.directory, scratch.root.appending(path: "away"))
        await #expect {
            try await store.edit {
                try $0.write("a", to: node(1))
                try FileManager.default.moveItem(at: old, to: away)
            }
        } throws: { "\($0)".contains("(graph-moved)") }
        try FileManager.default.moveItem(at: away, to: old)
        #expect(try await store.view(of: node(1)).versions.isEmpty)
        try await store.edit { try $0.write("a", to: node(1)) }
    }

    @Test func labelsAndTypedNodesGetNoType() async throws {
        let own = SystemNodes.hierarchyLabels["tags"]!
        try await store.edit { graph in
            try graph.insertEdge(from: SystemNodes.mimeTypes, .text("text"), to: node(5))
            try graph.insertEdge(from: node(5), .text("x-mine"), to: node(6))
            try graph.insertEdge(from: node(6), .node(SystemNodes.member), to: node(1))
            try graph.write("hello", to: node(1))
            try graph.insertEdge(from: node(2), .node(SystemNodes.name), to: node(3))
            try graph.write("a name", to: node(3))
            try graph.setData(.deleted, of: own)
            try graph.write("labels of tags", to: own)
            try graph.insertEdge(from: node(1), .text("a label"), to: node(2))
        }
        let label = try await plainLabels("a label")[0]
        try await store.edit { graph in
            try graph.setData(.deleted, of: label)
            try graph.write("another label", to: label)
        }
        #expect(
            try await store.types(of: [node(1), node(3), own, label])
                == [node(1): [MediaType("text", "x-mine")]])
    }

    /// As in `ge`, where the import of node files can leave such edges.
    @Test func edgesWithoutATextNameNoType() async throws {
        try await store.edit { graph in
            try graph.insertEdge(from: SystemNodes.mimeTypes, .text("text"), to: node(5))
            try graph.insertEdge(from: node(5), .text(""), to: node(6))
            try graph.insertEdge(from: SystemNodes.fileExtensions, .text(""), to: node(7))
            try graph.insertEdge(from: node(6), .node(SystemNodes.member), to: node(1))
            try graph.insertEdge(from: node(7), .node(SystemNodes.member), to: node(1))
        }
        #expect(try await store.types(of: [node(1)]) == [:])
        try await store.edit { try $0.write("hello", to: node(1)) }
        #expect(try await store.types(of: [node(1)]) == [node(1): [MediaType("text", "plain")]])
    }

    // MARK: Labels

    @Test func createsAPlainLabelOnce() async throws {
        try await store.edit { graph in
            // the same text, not composed
            try graph.insertEdge(from: node(1), .text("cafe\u{301}"), to: node(2))
            try graph.insertEdge(from: node(1), .text("caf\u{e9}"), to: node(3))
        }
        // after that of the system nodes, one with the label, its text and the edges
        #expect(try await store.ownChanges().count == 2)
        // and for a label that is there, only the edge
        let (edges, data) = (try await store.count("edge"), try await store.count("data"))
        try await store.edit { try $0.insertEdge(from: node(3), .text("caf\u{e9}"), to: node(2)) }
        #expect(try await store.count("edge") == edges + 1)
        #expect(try await store.count("data") == data)
        #expect(try await plainLabels("caf\u{e9}").count == 1)
        #expect(
            try await outgoing(node(1)) == ["caf\u{e9} \(node(2))", "caf\u{e9} \(node(3))"])
        await #expect(throws: GraphEditError.labelWithNul("a\0")) {
            try await store.edit { try $0.insertEdge(from: node(1), .text("a\0"), to: node(2)) }
        }
    }

    @Test func longLabelTexts() async throws {
        let text = String(repeating: "x", count: 2_000)
        try await store.edit { try $0.insertEdge(from: node(1), .text(text), to: node(2)) }
        let label = try await plainLabels(text)[0]
        #expect(try await store.label(label).shownText == text)
        let hash = ContentHash(of: Data(text.utf8))
        try FileManager.default.removeItem(at: store.blobs.url(for: hash))
        #expect(try await store.label(label).shownText == nil)
        #expect(try await store.label(label).missingText == hash)
        // it is still found by its text
        #expect(try await plainLabels(text) == [label])
    }

    /// Nothing stops for it, whether the file holds something else or can't be opened. Only a damaged
    /// one is fetched again: the other is there.
    @Test(arguments: [true, false]) func unreadableLabelTexts(isDamaged: Bool) async throws {
        let text = String(repeating: "x", count: 2_000)
        try await store.edit { try $0.insertEdge(from: node(1), .text(text), to: node(2)) }
        let label = try await plainLabels(text)[0]
        let hash = ContentHash(of: Data(text.utf8))
        let file = store.blobs.url(for: hash)
        if isDamaged {
            try Data("other".utf8).write(to: file)
        } else {
            try #require(chmod(file.path, 0) == 0)
        }
        #expect(try await store.label(label).missingText == (isDamaged ? hash : nil))
        #expect(try await outgoing(node(1)) == ["*@\(label) \(node(2))"])
        #expect(try await plainLabels(text) == [label])
        try await store.edit {
            try $0.insertEdge(from: node(1), .text(text), to: node(3))
            try $0.removeEdge(from: node(1), .plain(text: text), to: node(2))
        }
        #expect(try await outgoing(node(1)) == ["*@\(label) \(node(3))"])
    }

    /// A damaged file can have any length. The label's text isn't too long because of that, so it
    /// is fetched again. Only an intact file shows that the version understates its length.
    @Test func damageMakesNoTextTooLong() async throws {
        let text = String(repeating: "x", count: 2_000)
        try await store.edit { try $0.insertEdge(from: node(1), .text(text), to: node(2)) }
        let label = try await plainLabels(text)[0]
        let hash = ContentHash(of: Data(text.utf8))
        try Data(count: 70_000).write(to: store.blobs.url(for: hash))
        #expect(try await store.label(label).missingText == hash)

        let long = try store.blobs.store(Data(repeating: 0x61, count: 70_000)).hash!
        try await store.write {
            try $0.setData(.content(hash: long, size: 1, inline: nil), of: label)
        }
        #expect(try await store.label(label).kind == .plain([.notShown(long)]))
    }

    /// A label never gets a text that its hash doesn't confirm, so that it isn't taken for a twin
    /// of the label that has it.
    @Test func damagedTextsInTheDatabase() async throws {
        for text in ["keep", "drop"] {
            try await store.edit { try $0.insertEdge(from: node(1), .text(text), to: node(2)) }
        }
        let keep = try await plainLabels("keep")[0]
        try await store.damageData(ContentHash(of: Data("keep".utf8)), Data("drop".utf8))
        let label = try await store.label(keep)
        #expect(label.shownText == nil)
        #expect(label.missingText == nil)
        #expect(label.identity == .plain(text: "keep"))
        #expect(try await outgoing(node(1)) == ["drop \(node(2))", "*@\(keep) \(node(2))"])
        try await store.edit {
            try $0.removeEdge(from: node(1), .plain(text: "drop"), to: node(2))
        }
        #expect(try await outgoing(node(1)) == ["*@\(keep) \(node(2))"])
    }

    /// SQLite takes an entry of the index for one of the node before it if damage has made its id
    /// smaller. A view that took ids from there would end the app.
    @Test func damagedIndexOfData() async throws {
        let (directory, page, pageSize, next) = try await {
            let first = try scratch.store("damaged index")
            try await first.edit { try $0.insertEdge(from: node(1), .text("a"), to: node(2)) }
            let label = try #require(try await first.view(of: node(1)).outgoing.first).label.id
            // so that there is one after the label
            try await first.edit {
                try $0.setData(.inline(Data("b".utf8)), of: NodeID("zzzzzzzzzzzz")!)
            }
            let next = try await first.column(
                "SELECT min(n) FROM data WHERE n > '\(label)'")[0].text!
            _ = try await first.rows("PRAGMA wal_checkpoint(TRUNCATE)")
            return (
                first.directory,
                Int(try await first.column(
                    "SELECT rootpage FROM sqlite_schema WHERE name = 'data_n'")[0].int64!),
                Int(try await first.column("PRAGMA page_size")[0].int64!), next)
        }()
        let path = directory.appending(path: "graph.sqlite3")
        var bytes = try Data(contentsOf: path)
        let index = (page - 1) * pageSize..<page * pageSize
        let entry = try #require(bytes[index].firstRange(of: Data(next.utf8)))
        bytes[entry.lowerBound] = UInt8(ascii: "!")
        try bytes.write(to: path)

        let store = try LogStore(at: directory, options: scratch.options)
        #expect(try await store.view(of: node(1)).outgoing.count == 1)
    }

    /// Taking what a damaged row has in its place for a node id would end the app.
    @Test(arguments: ["s = 'bad' WHERE o", "l = 'bad' WHERE s", "o = 'bad' WHERE s"])
    func damagedNodeID(damage: String) async throws {
        try await store.edit {
            try $0.insertEdge(from: node(1), .text("a"), to: node(2))
            try $0.insertEdge(from: node(2), .text("b"), to: node(1))
            try $0.write("text", to: node(3))
            try $0.insertEdge(from: SystemNodes.tags, .text("tag"), to: node(5))
            try $0.insertEdge(from: node(5), .node(SystemNodes.member), to: node(6))
        }
        try await store.run(
            """
            UPDATE edge SET \(damage) = '\(node(1))';
            UPDATE edge SET l = 'bad' WHERE o = '\(node(5))';
            UPDATE edge SET l = 'bad' WHERE o IN (SELECT s FROM edge WHERE o = '\(node(3))')
            """)
        let error = LogStoreError.damagedDatabase(
            "it has \"bad\" where a node id belongs", code: "invalid-row")
        await #expect(throws: error) { try await store.view(of: node(1)) }
        await #expect(throws: error) { try await store.summary(of: node(6)) }
        await #expect(throws: error) { try await store.types(of: [node(3)]) }
        await #expect(throws: error) { try await store.nodes() }
        await #expect(throws: error) { try await store.edges() }
        #expect(try await store.view(of: node(4)).outgoing.isEmpty)
    }

    /// The label is shown by its id, and all else goes by the hash of its text.
    @Test func textsThatAreNotRead() async throws {
        let texts = [65_536, 65_537].map { String(repeating: "x", count: $0) }
        for text in texts {
            try await store.edit { try $0.insertEdge(from: node(1), .text(text), to: node(2)) }
        }
        #expect(try await store.label(try await plainLabels(texts[0])[0]).shownText == texts[0])
        let label = try await store.label(try await plainLabels(texts[1])[0])
        #expect(label.shownText == nil)
        #expect(label.missingText == nil)
        #expect(label.identity == .plain(text: texts[1]))
        try await store.edit {
            try $0.removeEdge(from: node(1), .plain(text: texts[1]), to: node(2))
        }
        #expect(try await store.view(of: node(1)).outgoing.count == 1)
    }

    /// The hash alone decides whether a file is right.
    @Test func wrongSizes() async throws {
        let text = String(repeating: "x", count: 2_000)
        let hash = try store.blobs.store(Data(text.utf8)).hash!
        let wrong = DataContent.content(hash: hash, size: 1 << 40, inline: nil)
        try await store.edit { try $0.insertEdge(from: node(1), .text("a"), to: node(2)) }
        let label = try await plainLabels("a")[0]
        try await store.write { try $0.setData(wrong, of: label) }
        #expect(try await store.label(label).shownText == text)
        try await store.receive([
            try operation([.setData(node(3), wrong, replaces: [])]),
            try operation([.setData(node(3), .inline(Data("b".utf8)), replaces: [])]),
        ])
        let contents = try #require(try await store.view(of: node(3)).conflict).contents
        #expect(contents.map(\.content).contains(.content(hash: hash, size: 2_000, inline: nil)))
    }

    @Test func textsThatAreNone() async throws {
        try await store.edit { try $0.insertEdge(from: node(1), .text("a"), to: node(2)) }
        let label = try await plainLabels("a")[0]
        for bytes in [Data([0xff]), Data("e\u{301}".utf8)] {
            try await store.write { try $0.setData(.inline(bytes), of: label) }
            #expect(try await store.label(label).kind == .plain([.invalid]))
            #expect(try await store.label(label).identity == .node(label))
        }
    }

    /// Two plain labels with one text, as two devices make them.
    private func twins(_ text: String) async throws -> [NodeID] {
        let labels = [node(91), node(92)]
        try await store.write { change in
            for label in labels {
                try change.insertEdge(LabelReader.membership(label))
                try change.setData(.inline(Data(text.utf8)), of: label)
            }
        }
        return labels
    }

    @Test func twinsAreOneLabel() async throws {
        let twins = try await twins("a")
        try await store.edit { graph in
            for label in twins { try graph.insertEdge(from: node(1), .node(label), to: node(2)) }
            try graph.insertEdge(from: node(1), .text("a"), to: node(3))
        }
        let view = try await store.view(of: node(1))
        #expect(Set(view.outgoing.map(\.label.identity)) == [.plain(text: "a")])
        #expect(view.outgoing.contains { $0.node == node(3) && $0.label.id == twins[0] })
        try await store.edit {
            try $0.removeEdge(from: node(1), .plain(text: "a"), to: node(2))
        }
        #expect(try await outgoing(node(1)) == ["a \(node(3))"])
        await #expect(throws: GraphEditError.edgeMissing(node(1), node(2))) {
            try await store.edit {
                try $0.removeEdge(from: node(1), .plain(text: "a"), to: node(2))
            }
        }
    }

    /// Whatever the label is, a view says the same of it as `label` does.
    @Test func labelsOfAView() async throws {
        let twins = try await twins("twin")
        let long = String(repeating: "x", count: 2_000)
        try await store.edit { graph in
            for text in ["a", "caf\u{e9}", long, "in conflict", "no text"] {
                try graph.insertEdge(from: node(1), .text(text), to: node(2))
            }
            for label in twins + [SystemNodes.favorites, node(1)] {
                try graph.insertEdge(from: node(2), .node(label), to: node(1))
            }
        }
        let (conflict, none) = (try await plainLabels("in conflict")[0], try await plainLabels("no text")[0])
        try await store.write {
            try $0.setData(.inline(Data("b".utf8)), of: conflict, replacing: SeenVersions(tags: []))
            try $0.setData(.deleted, of: none)
        }
        try FileManager.default.removeItem(
            at: store.blobs.url(for: ContentHash(of: Data(long.utf8))))
        let view = try await store.view(of: node(1))
        let labels = Set(view.outgoing.union(view.incoming).map(\.label))
        #expect(labels.count == 9)
        #expect(labels.filter(\.isNameInConflict).map(\.id) == [conflict])
        for label in labels { #expect(try await store.label(label.id) == label) }
    }

    /// A node can have as many labels as edges.
    @Test func aViewReadsItsPlainLabelsTogether() async throws {
        try await store.edit { graph in
            for (source, count) in [(1, 2), (2, 200)] {
                for n in 1...count {
                    try graph.insertEdge(from: node(source), .text("\(source) \(n)"), to: node(3))
                }
            }
        }
        let few = try await store.statementsOfView(of: node(1))
        #expect(try await store.statementsOfView(of: node(2)) == few)
    }

    /// The user saw the edge before the label's text arrived, and removes it after that,
    /// or the other way round.
    @Test(arguments: [false, true]) func removalWhileATextArrives(arrives: Bool) async throws {
        let text = String(repeating: "a", count: 1_025), bytes = Data(text.utf8)
        try await store.edit { try $0.insertEdge(from: node(1), .text(text), to: node(2)) }
        let file = store.blobs.url(for: ContentHash(of: bytes))
        if arrives { try FileManager.default.removeItem(at: file) }
        let seen = try #require(try await store.view(of: node(1)).outgoing.first).label
        #expect((seen.missingText != nil) == arrives)
        if arrives {
            _ = try store.blobs.store(bytes)
        } else {
            try FileManager.default.removeItem(at: file)
        }
        try await store.edit { try $0.removeEdge(from: node(1), seen.identity, to: node(2)) }
        #expect(try await store.view(of: node(1)).outgoing.isEmpty)
    }

    /// A label with a name of its own, found under a key.
    @Test func indexedLabels() async throws {
        try await store.edit { graph in
            try graph.insertEdge(from: node(5), .text("name"), to: node(6))
            try graph.setData(.inline(Data("Author".utf8)), of: node(6))
            try graph.insertEdge(from: SystemNodes.labels, .text("by"), to: node(5))
            try graph.insertEdge(from: node(1), .text("by"), to: node(2))
        }
        let edge = try #require(try await store.view(of: node(1)).outgoing.first)
        #expect(edge.label.id == node(5))
        #expect(edge.label.kind == .other(names: [.known("Author")], keys: [.known("by")]))
        #expect(edge.label.shownText == "Author")

        await #expect(throws: GraphEditError.indexPlainSink(try plainLabels("by")[0])) {
            let key = try await plainLabels("by")[0]
            try await store.edit {
                try $0.insertEdge(from: SystemNodes.labels, .text("x"), to: key)
            }
        }
        await #expect(throws: GraphEditError.indexKeyNotPlain(node(5))) {
            try await store.edit {
                try $0.insertEdge(from: SystemNodes.labels, .node(node(5)), to: node(7))
            }
        }
        try await store.edit {
            try $0.insertEdge(from: SystemNodes.labels, .text("by"), to: node(7))
        }
        await #expect(throws: GraphEditError.ambiguousLabel("by", [node(5), node(7)])) {
            try await store.edit { try $0.insertEdge(from: node(1), .text("by"), to: node(2)) }
        }
    }

    /// Another device can have written it. The text goes on meaning the plain label.
    @Test func indexEntryForAPlainLabel() async throws {
        try await store.edit { graph in
            for text in ["by", "other"] {
                try graph.insertEdge(from: node(1), .text(text), to: node(2))
            }
        }
        let (key, other) = (try await plainLabels("by")[0], try await plainLabels("other")[0])
        try await store.write {
            try $0.insertEdge(LogEdge(source: SystemNodes.labels, label: key, sink: other))
        }
        try await store.edit { try $0.insertEdge(from: node(3), .text("by"), to: node(4)) }
        #expect(try await store.edges(.source, node(3)).map(\.label) == [key])
        #expect(try await store.label(other).kind == .plain([.known("other")]))
    }

    /// In code point order, which isn't that of UTF-16. The second is a system label whose key the
    /// user has changed.
    @Test func showsTheFirstNameOrKey() async throws {
        let (first, second) = ("\u{fffd}", "\u{1f600}")
        try await store.edit { graph in
            for (number, text) in [(6, second), (7, first)] {
                try graph.insertEdge(from: node(5), .node(SystemNodes.name), to: node(number))
                try graph.setData(.inline(Data(text.utf8)), of: node(number))
                try graph.insertEdge(
                    from: SystemNodes.labels, .text(text), to: SystemNodes.descriptionLabel)
            }
            try graph.setData(
                .inline(Data("\u{1f601}".utf8)), of: SystemNodes.hierarchyLabels["description"]!)
        }
        #expect(try await store.label(node(5)).shownText == first)
        #expect(try await store.label(SystemNodes.descriptionLabel).shownText == first)
    }

    /// The new nodes would stay without the edge that they were made for.
    @Test func ambiguousTextsCreateNothing() async throws {
        try await store.edit { graph in
            for label in [5, 7] {
                try graph.insertEdge(from: SystemNodes.labels, .text("by"), to: node(label))
            }
        }
        let state = try await store.state()
        let ambiguous = GraphEditError.ambiguousLabel("by", [node(5), node(7)])
        try await store.edit { graph in
            #expect(throws: ambiguous) {
                try graph.insertEdge(from: node(1), .text("by"), to: node(2))
            }
            // it makes the node of the tag first
            #expect(throws: ambiguous) { try graph.addTag("by", to: node(1)) }
        }
        #expect(try await store.state() == state)
    }

    /// The text would lead to a label whose key nobody can see any more. If the key's text was
    /// changed too, its data outlives the deletion.
    @Test(arguments: [false, true]) func keyDeletedConcurrently(isEdited: Bool) async throws {
        let other = try scratch.store("other")
        try await store.edit { try $0.insertEdge(from: node(1), .text("by"), to: node(2)) }
        try await other.receiveAll(from: store)
        let key = try await plainLabels("by")[0]
        try await other.edit { graph in
            try graph.insertEdge(from: SystemNodes.labels, .text("by"), to: node(5))
            if isEdited { try graph.setData(.inline(Data("author".utf8)), of: key) }
        }
        _ = try await store.edit { try $0.deleteNode(key) }
        try await store.receiveAll(from: other)
        try await other.receiveAll(from: store)
        for device in [store, other] {
            #expect(
                try await device.edges(.source, SystemNodes.labels).contains {
                    $0.label == key && $0.sink == node(5)
                })
            try await device.edit {
                try $0.insertEdge(from: node(3), .text(isEdited ? "author" : "by"), to: node(4))
            }
            let label = try #require(try await device.edges(.source, node(3)).first?.label)
            #expect(![key, node(5)].contains(label))
        }
    }

    /// Each edge counts once, whichever places the node has in it.
    @Test func edgesDeletedWithANode() async throws {
        try await store.edit { graph in
            for (source, sink) in [(1, 2), (3, 4), (9, 9), (9, 5), (5, 9)] {
                try graph.insertEdge(from: node(source), .text("label"), to: node(sink))
            }
        }
        let label = try await plainLabels("label")[0]
        try await store.edit {
            for (source, sink) in [(label, node(1)), (node(1), label)] {
                try $0.insertEdge(from: source, .node(label), to: sink)
            }
        }
        #expect(try await store.edgesDeleted(with: node(9)) == DeletedEdges(ofNode: 3, labelled: 0))
        // the edge that makes it a plain label, and the last two
        let deleted = DeletedEdges(ofNode: 3, labelled: 5)
        #expect(try await store.edgesDeleted(with: label) == deleted)
        let before = try await store.count("edge")
        try await store.edit { try $0.deleteNode(label) }
        #expect(try await store.count("edge") == before - 8)
        await #expect(throws: GraphEditError.systemNode(SystemNodes.tags)) {
            try await store.edgesDeleted(with: SystemNodes.tags)
        }
    }

    /// The app shows a label in conflict in a row of its own. Removing that edge, or one with
    /// a text of it, must not take the other rows along.
    @Test func removalWithALabelInConflict() async throws {
        try await store.write { change in
            for (label, texts) in [(91, "ab"), (92, "a"), (93, "b"), (94, "ba")] {
                try change.insertEdge(LabelReader.membership(node(label)))
                for text in texts {
                    try change.setData(
                        .inline(Data("\(text)".utf8)), of: node(label),
                        replacing: SeenVersions(tags: []))
                }
                try change.insertEdge(edge(1, label, 2))
            }
        }
        let inConflict = try await store.label(node(91)).identity
        #expect(Set(try await store.view(of: node(1)).outgoing.map(\.label.identity)).count == 3)
        for (identity, left) in [(.plain(text: "a"), [91, 93, 94]), (inConflict, [93])]
            as [(GraphLabel.Identity, [Int])]
        {
            try await store.edit { try $0.removeEdge(from: node(1), identity, to: node(2)) }
            let labels = try await store.edges(.source, node(1)).map(\.label)
            #expect(Set(labels) == Set(left.map(node)))
        }
    }

    /// Two devices add an edge at once. A tag that the removal didn't list would bring the edge
    /// back on every device.
    @Test func removesEveryTagOfAnEdge() async throws {
        let other = try scratch.store("other")
        try await store.edit { try $0.insertEdge(from: node(1), .text("a"), to: node(2)) }
        try await other.receiveAll(from: store)
        for device in [store, other] {
            try await device.edit { try $0.insertEdge(from: node(1), .text("a"), to: node(2)) }
        }
        try await store.receiveAll(from: other)
        try await other.receiveAll(from: store)
        let added = LogEdge(source: node(1), label: try await plainLabels("a")[0], sink: node(2))
        for device in [store, other] {
            #expect(try await device.count("edge WHERE s = '\(node(1))'") == 3)
            #expect(try await device.edges(.source, node(1)) == [added])
            #expect(try await device.edges(.sink, node(2)) == [added])
        }
        try await store.edit { try $0.removeEdge(from: node(1), .plain(text: "a"), to: node(2)) }
        try await other.receiveAll(from: store)
        for device in [store, other] {
            #expect(try await device.edges(.source, node(1)).isEmpty)
        }
    }

    @Test func stubsAsLabels() async throws {
        try await store.edit { graph in
            try graph.insertEdge(from: SystemNodes.labels, .text("by"), to: node(5))
            try graph.insertEdge(from: node(5), .node(SystemNodes.mergedInto), to: node(6))
        }
        // the entry counts for the node that survived
        try await store.edit { try $0.insertEdge(from: node(1), .text("by"), to: node(2)) }
        #expect(try await store.view(of: node(1)).outgoing.map(\.label.id) == [node(6)])
        #expect(try await store.label(node(6)).shownText == "by")
        await #expect(throws: GraphEditError.labelIsMerged(node(5), [node(6)])) {
            try await store.edit {
                try $0.insertEdge(from: node(1), .node(node(5)), to: node(2))
            }
        }
        #expect(try await store.view(of: node(5)).isReappearedStub)
        try await store.write { change in
            for edge in try change.edges(.sink, node(5)) { try change.removeEdge(edge) }
        }
        #expect(try await !store.view(of: node(5)).isReappearedStub)
    }

    /// Only the system label redirects, and no typed text finds that one.
    @Test func typedMergedIntoIsNoRedirect() async throws {
        try await store.edit { graph in
            try graph.insertEdge(from: node(5), .text("merged-into"), to: node(6))
            try graph.insertEdge(from: node(1), .node(node(5)), to: node(2))
            try graph.insertEdge(from: SystemNodes.labels, .text("by"), to: node(5))
            try graph.insertEdge(from: node(3), .text("by"), to: node(4))
        }
        #expect(try await store.edges(.source, node(3)).map(\.label) == [node(5)])
        #expect(try await !store.view(of: node(5)).isReappearedStub)
    }

    /// The owner has to hear of each, since what is new there shows under none of the node's names.
    @Test func stubsWithSomethingNew() async throws {
        let (stub, survivor) = (node(1), node(2))
        func redirect(_ source: NodeID, _ sink: NodeID) -> LogEdge {
            LogEdge(source: source, label: SystemNodes.mergedInto, sink: sink)
        }
        let news: [LogAction] = [
            .setData(stub, .inline(Data("new".utf8)), replaces: []),
            .addEdge(redirect(stub, node(3))), .addEdge(redirect(survivor, stub)),
        ]
        for (n, new) in news.enumerated() {
            let store = try scratch.store("g\(n)")
            // A creation that arrives late and a deletion are nothing new.
            try await store.receive([
                try operation([
                    .addEdge(redirect(stub, survivor)), .addNode(stub, created: nil),
                    .setData(stub, .deleted, replaces: []),
                ])
            ])
            #expect(try await !store.view(of: stub).isReappearedStub)
            try await store.receive([try operation(counter: 1, [new])], at: 2)
            #expect(try await store.view(of: stub).isReappearedStub, "\(new)")
            #expect(try await store.summary(of: stub).isReappearedStub, "\(new)")
        }
    }

    @Test func listingOrder() {
        func label(_ n: Int, _ text: String?) -> GraphLabel {
            GraphLabel(id: node(n), kind: .plain(text.map { [.known($0)] } ?? []))
        }
        let ordered = [
            label(3, "B"), label(1, "a"), label(4, "a"),
            // equal to Swift, which compares composed characters
            label(8, "e\u{301}"), label(7, "\u{e9}"), label(0, "\u{fffd}"),
            label(9, "\u{1f600}"), label(2, nil),
        ]
        #expect(ordered.shuffled().sorted(by: GraphLabel.isListed(_:before:)) == ordered)
    }

    /// A summary says of a node what its view and that of `tags` say together.
    @Test func summaries() async throws {
        let (tag, twoNames, list, tagged, other) = (node(1), node(2), node(3), node(4), node(5))
        try await store.edit { graph in
            for (name, node) in [("t", tag), ("u", twoNames), ("v", twoNames)] {
                try graph.insertEdge(from: SystemNodes.tags, .text(name), to: node)
            }
            // a tag whose name has no text
            try graph.insertEdge(from: list, .text("label"), to: node(6))
            try graph.insertEdge(from: SystemNodes.tags, .node(node(6)), to: tag)
            for container in [tag, twoNames, list] {
                try graph.insertEdge(from: container, .node(SystemNodes.member), to: tagged)
            }
            // a link from a tag doesn't tag
            try graph.insertEdge(from: tag, .text("note"), to: other)
            try graph.insertEdge(from: other, .node(SystemNodes.mergedInto), to: tagged)
            try graph.insertEdge(from: list, .node(SystemNodes.mergedInto), to: tagged)
            try graph.setData(.inline(Data("name".utf8)), of: tagged)
        }
        for text in ["one", "two"] {
            _ = try await store.write {
                try $0.setData(.inline(Data(text.utf8)), of: other, replacing: SeenVersions(tags: []))
            }
        }
        let names = try await store.view(of: SystemNodes.tags).outgoing
        for node in try await store.nodes() {
            let (view, summary) = (try await store.view(of: node), try await store.summary(of: node))
            let containers = view.incoming.filter(\.label.identity.isMembership).map(\.node)
            #expect(summary.tags == Set(names.filter { containers.contains($0.node) }.map(\.label)))
            #expect(summary.isInConflict == (view.conflict != nil))
            #expect(summary.isReappearedStub == view.isReappearedStub)
        }
        let summary = try await store.summary(of: tagged)
        #expect(Set(summary.tags.map { $0.shownText ?? "-" }) == ["t", "u", "v", "-"])
        #expect(try await store.summary(of: other).isInConflict)
        #expect(try await store.summary(of: list).isReappearedStub)
    }

    // MARK: Data in conflict

    @Test func split() async throws {
        let texts = ["one", "two", "three"].map { DataContent.inline(Data($0.utf8)) }
        try await store.edit { graph in
            try graph.insertEdge(from: node(1), .text("in"), to: node(2))
            try graph.insertEdge(from: node(2), .text("loop"), to: node(2))
            try graph.insertEdge(from: node(3), .node(SystemNodes.mergedInto), to: node(2))
            try graph.insertEdge(from: SystemNodes.labels, .text("key"), to: node(2))
            try graph.insertEdge(from: SystemNodes.mimeTypes, .text("text"), to: node(5))
            try graph.insertEdge(from: node(5), .text("x-mine"), to: node(6))
            try graph.insertEdge(from: node(6), .node(SystemNodes.member), to: node(2))
        }
        for text in texts.prefix(2) {
            _ = try await store.write { try $0.setData(text, of: node(2), replacing: SeenVersions(tags: [])) }
        }
        let seen = try await store.view(of: node(2))
        let conflict = try #require(seen.conflict)
        #expect(conflict.contents.map(\.content) == Array(texts.prefix(2)))
        #expect(conflict.canSplit)
        // arrives after the user saw the others
        _ = try await store.write { try $0.setData(texts[2], of: node(2), replacing: SeenVersions(tags: [])) }
        try await store.edit { try $0.split(node(2), replacing: conflict.versions) }
        let left = try await store.view(of: node(2)).conflict?.contents.map(\.content)
        #expect(Set(left ?? []) == [texts[0], texts[2]])
        // the versions that the user saw aren't there any more
        await #expect(throws: GraphEditError.nothingToSplit(node(2))) {
            try await store.edit { try $0.split(node(2), replacing: conflict.versions) }
        }

        let copy = try #require(
            try await store.view(of: node(1)).outgoing.map(\.node).first { $0 != node(2) })
        let view = try await store.view(of: copy)
        #expect(view.versions.map(\.content) == [texts[1]])
        #expect(try await outgoing(copy) == ["loop \(copy)"])
        #expect(Set(view.incoming.map(\.node)) == [node(1), node(6), copy])
        let mine = [MediaType("text", "x-mine")]
        #expect(try await store.types(of: [node(2), copy]) == [node(2): mine, copy: mine])
    }

    /// Whoever keeps a version of a conflict hears that it is damaged, and nothing changes.
    @Test func damagedVersionsAreNotKept() async throws {
        let texts = ["right", "other"]
        try await store.receive(
            try texts.map { try operation([.setData(node(1), .inline(Data($0.utf8)), replaces: [])]) })
        let right = ContentHash(of: Data("right".utf8))
        try await store.damageData(right, Data("wrong".utf8))
        let before = try await store.dataVersions(of: node(1))
        let damaged = try #require(before.first { $0.content.hash == right }).content
        let seen = SeenVersions(tags: before.map(\.tag))
        await #expect(throws: LogStoreError.inlineDataDamaged(right)) {
            try await store.edit { try $0.setData(damaged, of: node(1), replacing: seen) }
        }
        await #expect(throws: LogStoreError.inlineDataDamaged(right)) {
            try await store.edit { try $0.split(node(1), replacing: seen) }
        }
        #expect(try await store.dataVersions(of: node(1)) == before)
        // the other one can be kept
        try await store.edit {
            try $0.setData(.inline(Data("other".utf8)), of: node(1), replacing: seen)
        }
        #expect(try await store.dataVersions(of: node(1)).count == 1)
    }

    /// Two devices can have set the same data, and the database can have wrong bytes for one.
    @Test func anIntactVersionIsUsed() async throws {
        let right = Data("right".utf8)
        let hash = ContentHash(of: right)
        try await store.receive([
            try operation([.setData(node(1), .inline(right), replaces: [])])
        ])
        try await store.damageData(hash, Data("wrong".utf8))
        let damaged = try await store.dataVersions(of: node(1))[0].content
        #expect(try await store.data(of: node(1)) == .content(hash: hash, size: 5, inline: Data("wrong".utf8)))
        try await store.receive([
            try operation(wall: 1_760_000_000_001, [.setData(node(1), .inline(right), replaces: [])])
        ])
        #expect(try await store.dataVersions(of: node(1)).map(\.content) == [damaged, .inline(right)])
        #expect(try await store.data(of: node(1)) == .content(hash: hash, size: 5, inline: right))
        // also in a conflict
        try await store.receive([
            try operation(
                wall: 1_760_000_000_002, [.setData(node(1), .inline(Data("other".utf8)), replaces: [])])
        ])
        let conflict = try #require(try await store.view(of: node(1)).conflict)
        #expect(conflict.contents.map(\.content) == [.inline(right), .inline(Data("other".utf8))])
    }

    /// The node must not lose its data because a deletion is the oldest version.
    @Test func splitKeepsNoDeletion() async throws {
        let texts = ["one", "two"].map { DataContent.inline(Data($0.utf8)) }
        try await store.receive([
            try operation(
                [.addEdge(edge(3, 2, 1))]
                    + ([.deleted] + texts).map { .setData(node(1), $0, replaces: []) })
        ])
        let conflict = try #require(try await store.view(of: node(1)).conflict)
        #expect(conflict.contents.map(\.content) == [.deleted] + texts)
        try await store.edit { try $0.split(node(1), replacing: conflict.versions) }
        #expect(try await store.view(of: node(1)).versions.map(\.content) == [texts[0]])
        let copies = try await store.edges(.source, node(3)).map(\.sink).filter { $0 != node(1) }
        #expect(copies.count == 1)
        #expect(try await store.view(of: copies[0]).versions.map(\.content) == [texts[1]])
    }

    @Test func aContentAndADeletionAreNotSplit() async throws {
        for content in [.inline(Data("one".utf8)), DataContent.deleted] {
            _ = try await store.write {
                try $0.setData(content, of: node(1), replacing: SeenVersions(tags: []))
            }
        }
        let conflict = try #require(try await store.view(of: node(1)).conflict)
        #expect(conflict.contents.count == 2)
        #expect(!conflict.canSplit)
    }

    /// A new change gives the length of the file, whatever the old one said.
    @Test func restatesTheLengthOfTheFile() async throws {
        let file = try store.blobs.store(Data(repeating: 0x61, count: 1_025))
        let wrong = DataContent.content(hash: file.hash!, size: 0, inline: nil)
        let two = DataContent.inline(Data("two".utf8))
        for target in [node(1), node(2)] {
            try await store.receive([
                try operation([
                    .addNode(target, created: nil), .setData(target, wrong, replaces: []),
                    .setData(target, two, replaces: []),
                ])
            ])
        }
        let conflict = try #require(try await store.view(of: node(1)).conflict)
        try await store.edit { try $0.split(node(1), replacing: conflict.versions) }
        #expect(try await store.view(of: node(1)).versions.map(\.content) == [file])
        try await store.edit { try $0.setData(wrong, of: node(2)) }
        #expect(try await store.view(of: node(2)).versions.map(\.content) == [file])
    }

    /// Other devices would take the wrong length from the log for good.
    @Test(arguments: [0, 70_000]) func writesNoLengthOfADamagedFile(length: Int) async throws {
        let file = try store.blobs.store(Data(repeating: 0x61, count: 2_000))
        let two = DataContent.inline(Data("two".utf8))
        for target in [node(1), node(2)] {
            try await store.receive([
                try operation([
                    .addNode(target, created: nil), .setData(target, file, replaces: []),
                    .setData(target, two, replaces: []),
                ])
            ])
        }
        try Data(count: length).write(to: store.blobs.url(for: file.hash!))
        let split = try #require(try await store.view(of: node(1)).conflict)
        try await store.edit { try $0.split(node(1), replacing: split.versions) }
        #expect(try await store.view(of: node(1)).versions.map(\.content) == [file])
        // as the app does it, with what it shows
        let kept = try #require(try await store.view(of: node(2)).conflict)
        let version = try #require(kept.contents.first { $0.content.hash == file.hash })
        try await store.edit {
            try $0.setData(version.content, of: node(2), replacing: kept.versions)
        }
        #expect(try await store.view(of: node(2)).versions.map(\.content) == [file])
    }

    /// Only a file that is here or that the bucket has may be named.
    @Test func keepsNoVersionThatIsGone() async throws {
        let bytes = Data(repeating: 0x41, count: 1_025)
        let gone = DataContent.content(hash: ContentHash(of: bytes), size: 1_025, inline: nil)
        let first = try operation([
            .setData(node(1), gone, replaces: []),
            .setData(node(1), .inline(Data("b".utf8)), replaces: []),
        ])
        try await store.receive([first])
        let conflict = try #require(try await store.view(of: node(1)).conflict)
        let last = try operation(
            counter: 1,
            [
                .setData(
                    node(1), .inline(Data("c".utf8)),
                    replaces: [.other(id(first), 0), .other(id(first), 1)])
            ])
        try await store.receive([last], at: 2)
        let state = try await store.state()
        func keep() async throws {
            try await store.edit {
                try $0.setData(gone, of: node(1), replacing: conflict.versions)
            }
        }
        await #expect { try await keep() } throws: { "\($0)".hasSuffix("(no-such-version)") }
        #expect(try await store.state() == state)

        // current on another node
        try await store.receive([try operation([.setData(node(2), gone, replaces: [])])], at: 3)
        try await keep()
        #expect(try await store.view(of: node(1)).conflict?.contents.count == 2)
        // only here
        try await store.edit { graph in
            try graph.setData(.deleted, of: node(1))
            try graph.setData(.deleted, of: node(2))
        }
        #expect(try store.blobs.store(bytes) == gone)
        try await store.edit { try $0.setData(gone, of: node(1)) }
        #expect(try await store.view(of: node(1)).versions.map(\.content) == [gone])
    }

    /// Some fail only after they have written something.
    @Test func refusedEditsLeaveNothing() async throws {
        try await store.ensureSystemNodes()
        try await store.edit { try $0.insertEdge(from: node(1), .text("plain"), to: node(2)) }
        let plain = try await plainLabels("plain")[0]
        let state = try await store.state()
        try await store.edit { graph in
            #expect(throws: GraphEditError.labelWithNul("a\0")) {
                try graph.addTag("a\0", to: node(1))
            }
            // Another program can have deleted it since the user chose it.
            #expect(throws: GraphEditError.labelMissing(node(3))) {
                try graph.insertEdge(from: node(1), .node(node(3)), to: node(2))
            }
            #expect(throws: GraphEditError.indexPlainSink(plain)) {
                try graph.insertEdge(from: SystemNodes.labels, .text("new"), to: plain)
            }
        }
        #expect(try await store.state() == state)
    }

    @Test func namesInConflict() async throws {
        try await store.edit { graph in
            try graph.insertEdge(from: node(1), .node(SystemNodes.name), to: node(2))
            try graph.insertEdge(from: node(3), .node(node(1)), to: node(4))
        }
        for text in ["a", "b"] {
            _ = try await store.write {
                try $0.setData(.inline(Data(text.utf8)), of: node(2), replacing: SeenVersions(tags: []))
            }
        }
        #expect(try await store.label(node(1)).isNameInConflict)
        #expect(try await store.view(of: node(1)).nameConflicts.map(\.node) == [node(2)])
        #expect(try await store.view(of: node(1)).conflict == nil)
        try await store.edit { try $0.setData(.inline(Data("a".utf8)), of: node(2)) }
        #expect(try await !store.label(node(1)).isNameInConflict)
    }

    @Test func splitRefusesPlainLabels() async throws {
        try await store.edit { try $0.insertEdge(from: node(1), .text("a"), to: node(2)) }
        let label = try await plainLabels("a")[0]
        await #expect(throws: GraphEditError.splitPlainLabel(label)) {
            try await store.edit { try $0.split(label, replacing: SeenVersions(tags: [])) }
        }
    }

    // MARK: Tags and lists

    @Test func tags() async throws {
        try await store.edit { graph in
            try graph.addTag(" t\n", to: node(1))
            try graph.addTag("t", to: node(2))
            try graph.addTag("caf\u{e9}", to: node(1))
            try graph.addTag("cafe\u{301}", to: node(2))
        }
        let tags = try await store.view(of: SystemNodes.tags).outgoing
        #expect(Set(tags.map(\.label.shownText)) == ["t", "caf\u{e9}"])
        #expect(tags.count == 2)
        for tag in tags {
            #expect(try await outgoing(tag.node) == [". \(node(1))", ". \(node(2))"])
        }
    }

    @Test func lists() async throws {
        for _ in 1...2 {
            try await store.edit {
                try $0.set(node(2), of: node(1), inList: SystemNodes.favorites, included: true)
            }
        }
        let lists = try await store.view(of: node(1)).outgoing
        #expect(lists.map(\.label.id) == [SystemNodes.favorites])
        #expect(try await outgoing(lists.first!.node) == [". \(node(2))"])
        try await store.edit {
            try $0.set(node(2), of: node(1), inList: SystemNodes.favorites, included: false)
        }
        #expect(try await outgoing(lists.first!.node) == [])
    }

    // MARK: Removing links and tags

    private func isUnreached(_ node: NodeID) async throws -> Bool {
        try await store.write { [blobs = store.blobs] in try $0.labelReader(blobs).isUnreached(node) }
    }

    /// The graph of `spec_unreachedNodes` in `ge`, where `gc` lists 2, 3, 9 and 8.
    @Test func unreachedNodes() async throws {
        try await store.edit { graph in
            try graph.insertEdge(from: .origin, .text("a"), to: node(1))
            try graph.insertEdge(from: node(2), .text("x"), to: node(3))
            try graph.insertEdge(from: node(3), .text("y"), to: node(2))
            try graph.insertEdge(from: SystemNodes.tags, .text("t"), to: node(4))
            try graph.insertEdge(from: node(4), .node(SystemNodes.member), to: node(5))
            try graph.insertEdge(from: SystemNodes.mimeTypes, .text("image"), to: node(6))
            try graph.insertEdge(from: node(6), .text("png"), to: node(7))
            try graph.insertEdge(from: node(7), .node(SystemNodes.member), to: node(8))
            try graph.insertEdge(from: node(9), .text("a"), to: node(1))
        }
        let label = try #require(try await plainLabels("a").first)
        try await store.edit { graph in
            try graph.change.insertEdge(LogEdge(source: label, label: SystemNodes.name, sink: node(10)))
        }
        var unreached: Set<NodeID> = []
        for node in try await store.nodes() where try await isUnreached(node) { unreached.insert(node) }
        #expect(unreached == [node(2), node(3), node(8), node(9)])
    }

    /// Two devices can make a list at once. If each went on with another one, the user would
    /// have two lists for good.
    @Test func usesTheFirstOfSeveralLists() async throws {
        // in code point order, capitals come first
        let lists = ["annnnnnnnnnn", "Znnnnnnnnnnn", "bnnnnnnnnnnn"].map { NodeID($0)! }
        try await store.edit { graph in
            for list in lists {
                try graph.insertEdge(from: node(1), .node(SystemNodes.favorites), to: list)
            }
            try graph.set(node(2), of: node(1), inList: SystemNodes.favorites, included: true)
        }
        #expect(try await store.edges(.sink, node(2)).map(\.source) == [lists[1]])
        #expect(try await store.view(of: node(1)).outgoing.count == 3)
    }

    @Test func removingTheLastLinkIsRefused() async throws {
        let (child, folder) = (node(1), node(2))
        let named = GraphLabel.Identity.plain(text: "child")
        try await store.edit { graph in
            try graph.insertEdge(from: .origin, .text("folder"), to: folder)
            try graph.insertEdge(from: .origin, .text("child"), to: child)
            try graph.insertEdge(from: folder, .text("child"), to: child)
            try graph.set(child, of: .origin, inList: SystemNodes.favorites, included: true)
        }
        // the folder still leads to it
        try await store.edit { try $0.removeLink(from: folder, named, to: child, evenIfLost: false) }
        // the list of favorites, which it is in only as a child, doesn't count
        let before = try await store.view(of: child)
        await #expect(throws: GraphEditError.wouldBeLost(child)) {
            try await store.edit { try $0.removeLink(from: .origin, named, to: child, evenIfLost: false) }
        }
        #expect(try await store.view(of: child) == before)
        try await store.edit { try $0.removeLink(from: .origin, named, to: child, evenIfLost: true) }
        #expect(try await store.view(of: child).incoming.isEmpty)
        #expect(try await isUnreached(child))
        // one that couldn't be reached before isn't asked about
        try await store.edit { try $0.insertEdge(from: node(3), .text("child"), to: child) }
        try await store.edit { try $0.removeLink(from: node(3), named, to: child, evenIfLost: false) }
    }

    /// With another link left, the node stays in the list.
    @Test func removingOneOfTwoLinks() async throws {
        try await store.edit { graph in
            for text in ["a", "b"] { try graph.insertEdge(from: .origin, .text(text), to: node(1)) }
            try graph.set(node(1), of: .origin, inList: SystemNodes.worse, included: true)
            try graph.removeLink(from: .origin, .plain(text: "a"), to: node(1), evenIfLost: false)
        }
        #expect(try await store.view(of: node(1)).incoming.map(\.label.shownText).sorted { $0! < $1! } == [".", "b"])
    }

    @Test func removingTags() async throws {
        let tag = GraphLabel.Identity.plain(text: "t")
        try await store.edit { graph in
            try graph.addTag("t", to: node(1))
            // a second tag node of the name, as two devices can make
            try graph.insertEdge(from: SystemNodes.tags, .text("t"), to: node(2))
            try graph.insertEdge(from: node(2), .node(SystemNodes.member), to: node(1))
        }
        await #expect(throws: GraphEditError.wouldBeLost(node(1))) {
            try await store.edit { try $0.removeTag(tag, from: node(1), evenIfLost: false) }
        }
        #expect(try await store.view(of: node(1)).incoming.count == 2)
        try await store.edit { graph in
            try graph.insertEdge(from: .origin, .text("a"), to: node(1))
            // it doesn't say that the node has the tag
            try graph.insertEdge(from: node(2), .text("note"), to: node(1))
            try graph.removeTag(tag, from: node(1), evenIfLost: false)
        }
        #expect(Set(try await store.view(of: node(1)).incoming.map(\.label.shownText)) == ["a", "note"])
        await #expect(throws: GraphEditError.tagMissing(node(1))) {
            try await store.edit { try $0.removeTag(tag, from: node(1), evenIfLost: false) }
        }
    }

    /// A tag has lists as any node does, and they lead to the node too.
    @Test func removingATagAlsoRemovesItFromTheLists() async throws {
        let tag = GraphLabel.Identity.plain(text: "t")
        try await store.edit { graph in
            try graph.addTag("t", to: node(1))
            let tagNode = try #require(try graph.change.edges(.source, SystemNodes.tags).first?.sink)
            for list in [SystemNodes.favorites, SystemNodes.worse] {
                try graph.set(node(1), of: tagNode, inList: list, included: true)
            }
        }
        await #expect(throws: GraphEditError.wouldBeLost(node(1))) {
            try await store.edit { try $0.removeTag(tag, from: node(1), evenIfLost: false) }
        }
        #expect(try await store.view(of: node(1)).incoming.count == 3)
        try await store.edit { try $0.removeTag(tag, from: node(1), evenIfLost: true) }
        #expect(try await store.view(of: node(1)).incoming.isEmpty)
        #expect(try await isUnreached(node(1)))
    }

    // MARK: Following changes

    @Test(.timeLimit(.minutes(1))) func changes() async throws {
        var changes = await store.changes().makeAsyncIterator()
        try await store.edit { try $0.insertEdge(from: node(1), .text("a"), to: node(2)) }
        await changes.next()
        let other = try LogStore(at: store.directory, options: scratch.options)
        try await other.edit { try $0.insertEdge(from: node(1), .text("a"), to: node(3)) }
        await changes.next()
        #expect(try await store.view(of: node(1)).outgoing.count == 2)
        // The sync service hears of what it has to send by the same. (Any program's notification
        // would do for an edit of the other store.)
        try await store.run("UPDATE meta SET value = 'synced' WHERE key = 'mode'")
        try await store.edit { try $0.insertEdge(from: node(1), .text("a"), to: node(4)) }
        await changes.next()
    }
}

extension LogStore {
    /// Gives the database other bytes for the data with this hash.
    func damageData(_ hash: ContentHash, _ bytes: Data) async throws {
        try await transaction(by: .engine) {
            try db.run("UPDATE data SET inline = ? WHERE hash = ?", [bytes, hash])
        }
    }
}
