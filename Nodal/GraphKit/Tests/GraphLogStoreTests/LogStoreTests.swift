import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

@Suite struct LogStoreTests {
    let scratch: Scratch

    init() throws { scratch = try Scratch() }

    // MARK: Opening

    /// Without the mode, nobody can say whether an edit may sync.
    @Test func writesNothingWithoutAMode() async throws {
        let store = try scratch.store("g")
        try await store.run("DELETE FROM meta WHERE key = 'mode'")
        await #expect(throws: GraphStoreError.missingMetadata(key: "mode")) {
            try await store.write { try $0.addNode(node(1)) }
        }
        #expect(try await store.count("change") == 0)
    }

    /// The schema is the one in the specification.
    @Test func schema() throws {
        var root = URL(filePath: #filePath)
        for _ in 0..<5 { root.deleteLastPathComponent() }
        let chapter = try String(
            contentsOf: root.appending(path: "docs/storage-sync/local-database.md"),
            encoding: .utf8)
        let specified = try #require(
            chapter.components(separatedBy: "```sql\n").dropFirst().first?
                .components(separatedBy: "```").first)
        func words(_ sql: String) -> [Substring] {
            sql.split(separator: "\n").flatMap { line in
                line.prefix(upTo: line.range(of: "--")?.lowerBound ?? line.endIndex)
                    .split(whereSeparator: \.isWhitespace)
            }
        }
        #expect(words(specified) == words(LogSchema.sql))
    }

    @Test func createsAndOpens() async throws {
        let store = try scratch.store("g")
        let device = try await store.deviceID()
        #expect(try await store.nodes() == [.origin])
        #expect(try await store.count("change") == 0)
        #expect(throws: GraphStoreError.alreadyExists(store.directory)) {
            try scratch.store("g")
        }
        let again = try LogStore(at: store.directory, options: scratch.options)
        #expect(try await again.deviceID() == device)
        #expect(try await again.graphID() == testGraph)
    }

    /// Two nodes of one id would be one node, and two devices of one id would write one log. Each
    /// character and byte takes most of its values, in every place.
    @Test func newIDsAreRandom() async throws {
        let store = try LogStore.create(
            at: scratch.root.appending(path: "a"), options: scratch.options)
        let other = try LogStore.create(
            at: scratch.root.appending(path: "b"), options: scratch.options)
        #expect(try await store.graphID() != other.graphID())
        let joined = try scratch.store("c", graph: try await store.graphID())
        #expect(try await store.deviceID() != joined.deviceID())
        try await store.write { for _ in 0..<200 { _ = try $0.createNode() } }
        let nodes = try await store.nodes().filter { $0 != .origin }.map { Array("\($0)") }
        #expect(nodes.count == 200)
        for place in 0..<12 { #expect(Set(nodes.map { $0[place] }).count > 40) }
        let devices = (0..<1_000).map { _ in Array(DeviceID.random().bytes) }
        for place in 0..<16 { #expect(Set(devices.map { $0[place] }).count > 200) }
    }

    /// Else a loss of power could take a new graph with the edits in it. Here the first directory
    /// that is there can't be opened for a flush, while others can be made and found in it.
    @Test func flushesTheNamesOfWhatItMakes() throws {
        let parent = scratch.root.appending(path: "p")
        let there = parent.appending(path: "there")
        try FileManager.default.createDirectory(at: there, withIntermediateDirectories: true)
        #expect(chmod(parent.path, 0o300) == 0)
        defer { chmod(parent.path, 0o700) }
        for name in ["g", "a/b/g"] {
            #expect(throws: GraphStoreError.fileSystem(path: parent.path, errno: EACCES)) {
                try LogStore.create(at: parent.appending(path: name), options: scratch.options)
            }
        }
        // The app may not be allowed to open what is above a directory that the user chose.
        _ = try LogStore.create(at: there, options: scratch.options)
    }

    /// What a creation leaves that was interrupted, before and after the first
    /// page was written.
    @Test(arguments: ["", "PRAGMA journal_mode = WAL"])
    func interruptedCreation(sql: String) async throws {
        let directory = scratch.root.appending(path: "g")
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        try SQLiteConnection(
            path: directory.appending(path: LogStore.databaseFileName).path, create: true
        ).execute(sql)
        #expect(throws: GraphStoreError.notAGraph(directory)) {
            try LogStore(at: directory, options: scratch.options)
        }
        // Not if there is anything else.
        let other = directory.appending(path: "blobs/file")
        try FileManager.default.createDirectory(
            at: other.deletingLastPathComponent(), withIntermediateDirectories: true)
        try Data().write(to: other)
        #expect(throws: GraphStoreError.alreadyExists(directory)) {
            try LogStore.create(at: directory, options: scratch.options)
        }
        try FileManager.default.removeItem(at: other)
        let store = try LogStore.create(at: directory, options: scratch.options)
        try await store.write { try $0.addNode(node(1)) }
        #expect(try await store.nodeExists(node(1)))
    }

    @Test func createsAGraphWhereOnlyFinderHasWritten() throws {
        let directory = scratch.root.appending(path: "g"), file = directory.appending(path: ".DS_Store")
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        try FileManager.default.createDirectory(at: file, withIntermediateDirectories: true)
        #expect(try !LogStore.isFree(directory), "a folder isn't Finder's")
        try FileManager.default.removeItem(at: file)
        try Data("x".utf8).write(to: file)
        #expect(try LogStore.isFree(directory))
        _ = try LogStore.create(at: directory, options: scratch.options)
        #expect(try !LogStore.isFree(directory))
        #expect(try Data(contentsOf: file) == Data("x".utf8))
    }

    /// Whoever asks has no lock of the graph, and a close that moved the WAL into the database
    /// would remove the `-wal` by its path, where another graph can be by then.
    @Test func askingWhetherADirectoryIsFreeRemovesNoFiles() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.addNode(node(1)) }
        // What a program leaves that ends without closing its database.
        let left = scratch.root.appending(path: "left")
        try FileManager.default.createDirectory(at: left, withIntermediateDirectories: true)
        for name in ["graph.sqlite3", "graph.sqlite3-wal"] {
            try FileManager.default.copyItem(
                at: store.directory.appending(path: name), to: left.appending(path: name))
        }
        let wal = try Data(contentsOf: left.appending(path: "graph.sqlite3-wal"))
        #expect(!wal.isEmpty)
        #expect(try !LogStore.isFree(left))
        #expect(try Data(contentsOf: left.appending(path: "graph.sqlite3-wal")) == wal)
        #expect(try await LogStore(at: left, options: scratch.options).nodeExists(node(1)))
    }

    /// `ge` has the same cases (SQLiteGraphSpec.hs).
    @Test func tellsAGraphWithoutItsDatabase() throws {
        let hash = String(repeating: "ab", count: 32)
        let blob = "blobs/ab/\(hash)"
        let cases: [(files: [String], isMissing: Bool)] = [
            ([], false), ([".DS_Store", "notes.json", "x.data"], false),
            (["blobs/"], false), (["blobs"], false),
            (["blobs/photo.jpg", "blobs/ab/x", "blobs/cd/\(hash)", "blobs/\(hash)"], false),
            (["blobs/ab/\(hash.uppercased())"], false),
            ([blob], true), ([blob, ".DS_Store", "notes.json"], true),
            (["graph.sqlite3-wal", "blobs/"], true), (["graph.sqlite3-shm"], true),
            (["graph.sqlite3-journal"], true), (["sync.lock"], true),
            (["long-write.lock"], true), (["waiting-edit.lock"], true),
            ([blob, "sync.lock", "000000000000.json"], false), ([blob, "0daCJjMrQel8.data"], false),
            ([blob, "sync.lock", "graph.sqlite3"], false),
        ]
        for (index, (files, isMissing)) in cases.enumerated() {
            let directory = scratch.root.appending(path: "\(index)")
            try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
            for name in files {
                let file = directory.appending(path: name)
                try FileManager.default.createDirectory(
                    at: name.hasSuffix("/") ? file : file.deletingLastPathComponent(),
                    withIntermediateDirectories: true)
                if !name.hasSuffix("/") { try Data("x".utf8).write(to: file) }
            }
            #expect(LogStore.lacksDatabase(directory) == isMissing, "\(files)")
            guard isMissing else { continue }
            let before = try contents(of: directory)
            #expect(throws: GraphStoreError.databaseMissing(directory)) {
                try LogStore(at: directory, options: scratch.options)
            }
            #expect(throws: GraphStoreError.databaseMissing(directory)) {
                try LogStore.create(at: directory, options: scratch.options)
            }
            #expect(try !LogStore.isFree(directory))
            #expect(try contents(of: directory) == before)
        }
        #expect(!LogStore.lacksDatabase(scratch.root.appending(path: "nowhere")))
    }

    /// All that is in a directory, with the bytes of the files.
    private func contents(of directory: URL) throws -> [String: Data?] {
        let names = try FileManager.default.subpathsOfDirectory(atPath: directory.path)
        return Dictionary(uniqueKeysWithValues: names.map {
            ($0, try? Data(contentsOf: directory.appending(path: $0)))
        })
    }

    @Test func createsNothingInICloudDrive() throws {
        let drive = scratch.root.appending(path: "Library/Mobile Documents")
        try FileManager.default.createDirectory(at: drive, withIntermediateDirectories: true)
        var options = scratch.options
        options.places = GraphPlaces(home: scratch.root)
        let directory = drive.appending(path: "g")
        #expect(throws: GraphStoreError.inICloudDrive(directory)) {
            try LogStore.create(at: directory, options: options)
        }
        #expect(!FileManager.default.fileExists(atPath: directory.path))
    }

    @Test func otherDatabasesStay() throws {
        let directory = scratch.root.appending(path: "g")
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        let file = directory.appending(path: LogStore.databaseFileName)
        try SQLiteConnection(path: file.path, create: true).execute("CREATE TABLE t (a)")
        let before = try Data(contentsOf: file)
        #expect(throws: GraphStoreError.alreadyExists(directory)) {
            try LogStore.create(at: directory, options: scratch.options)
        }
        #expect(try Data(contentsOf: file) == before)
        #expect(throws: GraphStoreError.unexpectedSchema(found: 0)) {
            try LogStore(at: directory, options: scratch.options)
        }
    }

    /// One of several programs creates the graph, and the others say so.
    @Test func simultaneousCreations() async throws {
        for round in 0..<20 {
            let directory = scratch.root.appending(path: "g\(round)")
            let created = await withTaskGroup(of: Result<GraphID, any Error>.self) { group in
                for _ in 0..<4 {
                    group.addTask {
                        do {
                            let graph = GraphID.random()
                            _ = try LogStore.create(
                                at: directory, graph: graph, options: scratch.options)
                            return .success(graph)
                        } catch { return .failure(error) }
                    }
                }
                return await group.reduce(into: []) { $0.append($1) }
            }
            var graphs: [GraphID] = []
            for result in created {
                switch result {
                case .success(let graph): graphs.append(graph)
                case .failure(let error):
                    #expect(error as? GraphStoreError == .alreadyExists(directory))
                }
            }
            let store = try LogStore(at: directory, options: scratch.options)
            #expect(graphs == [try await store.graphID()])
        }
    }

    /// A program that has been open for long must not misread it.
    @Test func readingChecksTheVersionToo() async throws {
        let store = try scratch.store("g", mode: .synced)
        try await store.run("PRAGMA user_version = 5")
        let newer = GraphStoreError.newerSchema(found: 5, supported: 4)
        await #expect(throws: newer) { try await store.view(of: .origin) }
        await #expect(throws: newer) { try await store.nodes() }
        await #expect(throws: newer) { try await store.edges() }
        await #expect(throws: newer) { try await store.data(of: .origin) }
        await #expect(throws: newer) { try await store.times(of: .origin) }
        await #expect(throws: newer) { try await store.notices() }
        await #expect(throws: newer) { try await store.devices() }
        await #expect(throws: newer) { try await store.wants() }
        await #expect(throws: newer) { try await store.filesInLog(after: 0, through: 9) }
    }

    @Test func connectionSettings() throws {
        try FileManager.default.createDirectory(
            at: scratch.root.appending(path: "g"), withIntermediateDirectories: true)
        for create in [true, false] {
            let db = try LogStore.openDatabase(
                in: scratch.root.appending(path: "g"), create: create)
            #expect(try Self.settings(db) == Self.flushed)
        }
    }

    /// The first statement that reads the database can already recover what an interrupted
    /// program left, so both are set by then. It fails here, and ends the script.
    @Test func flushesFullyBeforeTheFirstRead() throws {
        let file = scratch.root.appending(path: "no database")
        try Data(repeating: 1, count: 4_096).write(to: file)
        let db = try SQLiteConnection(path: file.path, create: false)
        #expect {
            try db.execute(LogStore.settings)
        } throws: {
            guard case GraphStoreError.sqlite(26 /* SQLITE_NOTADB */, _, _) = $0 else { return false }
            return true
        }
        for name in ["fullfsync", "checkpoint_fullfsync"] {
            #expect(try #require(try db.row("PRAGMA \(name)")).int(0) == 1, "\(name)")
        }
    }

    /// What decides whether commits and checkpoints reach stable storage, how large the WAL
    /// stays, how long a program waits for another one, and how much it keeps in memory.
    private static func settings(_ db: SQLiteConnection) throws -> [String: Int64] {
        let names = [
            "synchronous", "fullfsync", "checkpoint_fullfsync", "journal_size_limit",
            "foreign_keys", "busy_timeout", "cache_size",
        ]
        return try Dictionary(uniqueKeysWithValues: names.map {
            ($0, try #require(try db.row("PRAGMA \($0)")).int(0))
        })
    }
    private static let flushed: [String: Int64] = [
        "synchronous": 2, "fullfsync": 1, "checkpoint_fullfsync": 1,
        "journal_size_limit": 67_108_864, "foreign_keys": 0, "busy_timeout": 5000,
        "cache_size": -8000,
    ]

    /// SQLite's own defaults would flush nothing fully, so each kind of connection sets it: one
    /// that creates a graph, opens it, or only reads, and each before it commits.
    @Test func everyConnectionFlushesFully() async throws {
        func settings(_ store: isolated LogStore) throws -> [String: Int64] {
            try Self.settings(store.db)
        }
        let store = try scratch.store("g")
        #expect(try await settings(store) == Self.flushed)
        for readOnly in [false, true] {
            let other = try LogStore(
                at: store.directory, options: scratch.options, readOnly: readOnly)
            #expect(try await settings(other) == Self.flushed)
        }
        // What can be received or made again waits for no flush, but its checkpoints do.
        _ = try await store.transaction(by: .engine) {}
        #expect(
            try await settings(store)
                == Self.flushed.merging(["synchronous": 1, "fullfsync": 0]) { $1 })
        try await store.write { try $0.addNode(node(1)) }
        #expect(try await settings(store) == Self.flushed)
    }

    /// A program that shows the error may go on, and then there is no change.
    @Test func anActionThatIsTooLargeLeavesNothing() async throws {
        let store = try scratch.store("g")
        let content = DataContent.inline(Data(count: ItemReader.itemCap + 1))
        try await store.write { change in
            #expect(throws: OperationLimitError.self) { try change.setData(content, of: .origin) }
        }
        #expect(try await store.count("change") == 0)
        #expect(try await store.count("node_time") == 0)
    }

    /// The other edits of the change stay as they are, also when the refused one filled a row.
    @Test func aRefusedEditLeavesTheOthers() async throws {
        struct Failure: Error {}
        let (a, b) = (try scratch.store("a", itemCap: 300), try scratch.store("b", itemCap: 300))
        let tooLarge = DataContent.inline(Data(count: ItemReader.itemCap + 1))
        for (store, isRefusing) in [(a, true), (b, false)] {
            try await store.write { change in
                func refuse() {
                    guard isRefusing else { return }
                    #expect(throws: OperationLimitError.self) {
                        try change.setData(tooLarge, of: node(99))
                    }
                    #expect(throws: Failure.self) {
                        try change.whole {
                            for n in 50..<70 { try change.insertEdge(edge(n, 1, n)) }
                            throw Failure()
                        }
                    }
                }
                refuse()
                for n in 1...5 { try change.insertEdge(edge(n, 1, n + 1)) }
                refuse()
                for n in 6...20 { try change.insertEdge(edge(n, 1, n + 1)) }
                refuse()
            }
        }
        let written = try #require(LogOperation.decode(try await a.ownChanges()[0]).valid)
        #expect(written.actions == LogOperation.decode(try await b.ownChanges()[0]).valid?.actions)
        #expect(try await a.nodes() == b.nodes())
        try await a.expectRebuilds()
    }

    /// Whichever reading of a segment sees other bytes, the tables are what the log gives.
    @Test(arguments: [ItemReader.itemCap, 100]) func bytesThatChange(itemCap: Int) async throws {
        final class Reads: Sendable { let count = Mutex(0) }
        let segments = try [1, 2].map { n in
            LogSegment.encode(
                graph: testGraph, device: otherDevice, positions: 1...1,
                operations: [try operation((0..<5).map { .addNode(node(10 * n + $0), created: nil) })])
        }
        var received = 0
        for change in 1..<100 {
            let store = try scratch.store("\(change)", mode: .synced, itemCap: itemCap)
            let reads = Reads()
            let source = ByteSource(count: segments[0].count) { range in
                let count = reads.count.withLock { $0 += 1; return $0 }
                return Data(segments[count < change ? 0 : 1][range])
            }
            let tag = testTag(segments[0])
            do {
                _ = try await store.receive(
                    segment: source, of: otherDevice, positions: 1...1, tag: tag)
                received += 1
            } catch let error as LogStoreError {
                #expect(error.description.hasSuffix("(changed-while-read)"))
                #expect(try await store.count("change") == 0)
            }
            try await store.expectRebuilds()
            if reads.count.withLock(\.self) < change { break }
        }
        #expect(received > 0)
    }

    /// Two that look the same get the first digits of their ids, and one without a name is
    /// shown by them alone. A retired device keeps its name, and its changes show it.
    @Test func namesOfDevices() async throws {
        let store = try scratch.store("g", mode: .synced)
        for (n, name) in [
            (1, "Caf\u{e9}"), (2, " Cafe\u{301}\n"), (3, "Cafe"), (4, " "), (5, ""),
        ] {
            let device = testDevice(UInt8(n)).hex
            try await store.run(
                """
                INSERT INTO device (device, name, count, read_to)
                VALUES (x'\(device)', '\(name)', 0, 0)
                """)
        }
        let second = testDevice(2).hex
        try await store.run(
            "UPDATE device SET retired_ms = 1, retired_by = device WHERE device = x'\(second)'")
        for (n, label) in [
            (1, "Caf\u{e9} (010101)"), (2, "Cafe\u{301} (020202)"), (3, "Cafe"), (4, "040404"),
            (5, "050505"),
        ] {
            // byte by byte, since `==` finds the two names equal
            #expect(try await store.label(of: testDevice(UInt8(n))).utf8.elementsEqual(label.utf8))
        }
    }

    @Test func aLocalGraphWantsNothing() async throws {
        let store = try scratch.store("g")
        let hash = ContentHash(of: Data([1]))
        await #expect(throws: LogStoreError.blobMissing(hash)) { try await store.want(hash) }
        #expect(try await store.count("blob_want") == 0)
    }

    @Test(arguments: 1...3) func prototypeDatabases(version: Int) async throws {
        let store = try scratch.store("g")
        try await store.run("PRAGMA user_version = \(version)")
        #expect(throws: LogStoreError.prototypeDatabase) {
            try LogStore(at: store.directory, options: scratch.options)
        }
    }

    @Test func refusesNewerSchemaAndMaintenance() async throws {
        let store = try scratch.store("g")
        let other = try LogStore(at: store.directory, options: scratch.options)
        // Another program changes the database while this one has it open.
        try await other.run("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
        await #expect(throws: GraphStoreError.inMaintenance(.rebuilding)) {
            try await store.write { try $0.addNode(node(1)) }
        }
        try await other.run("PRAGMA user_version = 5")
        await #expect(throws: GraphStoreError.newerSchema(found: 5, supported: 4)) {
            try await store.write { try $0.addNode(node(1)) }
        }
        #expect(GraphStoreError.newerSchema(found: 5, supported: 4).description
            .hasSuffix("(newer-database)"))
        #expect(throws: GraphStoreError.newerSchema(found: 5, supported: 4)) {
            try LogStore(at: store.directory, options: scratch.options)
        }
    }

    /// Nor can it be read.
    @Test func refusesAGraphThatIsBeingRemoved() async throws {
        let store = try scratch.store("g")
        try await store.run("INSERT INTO meta VALUES ('maintenance', 'later')")
        // Of a version to come: only writing needs to know it.
        _ = try LogStore(at: store.directory, options: scratch.options)
        try await store.run("UPDATE meta SET value = 'removing' WHERE key = 'maintenance'")
        let refusal = GraphStoreError.inMaintenance(.removing)
        for isReadOnly in [false, true] {
            #expect(throws: refusal) {
                try LogStore(at: store.directory, options: scratch.options, readOnly: isReadOnly)
            }
        }
        // One that has it open
        #expect(try await store.maintenance() == .removing)
        #expect(try await !store.syncState().mayConnect)
        for writer in [LogStore.Writer.client, .request, .engine, .rebuild] {
            await #expect(throws: refusal, "\(writer)") {
                try await store.transaction(by: writer) {}
            }
        }
    }

    @Test func readOnly() async throws {
        let store = try scratch.store("g")
        let reader = try LogStore(at: store.directory, options: scratch.options, readOnly: true)
        await #expect(throws: LogStoreError.readOnly) {
            try await reader.write { try $0.addNode(node(1)) }
        }
    }

    // MARK: Writing

    @Test func oneChangeIsOneOperation() async throws {
        let store = try scratch.store("g")
        let device = try await store.deviceID()
        try await store.write { change in
            try change.insertEdge(edge(1, 2, 3))
            try change.setData(.inline(Data("hi".utf8)), of: node(1))
        }
        let bytes = try #require(try await store.ownChanges().first)
        let written = try #require(LogOperation.decode(bytes).valid)
        #expect(written == LogOperation(
            device: device, timestamp: HLC(wall: 1_760_000_000_000, counter: 0),
            random: written.random, program: "test 1", zone: 540,
            actions: [
                .addNode(node(1), created: nil), .addNode(node(3), created: nil),
                .addEdge(edge(1, 2, 3)),
                .setData(node(1), .inline(Data("hi".utf8)), replaces: []),
            ]))
        #expect(try await store.change(id(bytes)) == bytes)
        #expect(try await store.change(ChangeID.random()) == nil)
        #expect(try await store.column("SELECT not_sent FROM change") == [.integer(1)])
        #expect(try await store.states() == [3])
        // The label exists as long as the edge does.
        #expect(try await store.nodes() == [.origin, node(1), node(2), node(3)])
        try await store.write { _ = try $0.removeEdge(edge(1, 2, 3)) }
        #expect(try await store.nodes() == [.origin, node(1), node(3)])
        #expect(try await store.clock() == HLC(wall: 1_760_000_000_000, counter: 1))
        // Each names the one before it, by its id.
        let second = try #require(LogOperation.decode(try await store.ownChanges()[1]).valid)
        #expect(second.previous == id(bytes))
        #expect(second.actions == [.removeEdge(edge(1, 2, 3), removed: [.other(id(bytes), 2)])])
        #expect(try await store.column("SELECT value FROM meta WHERE key = 'previous'")
            == [.integer(2)])
        // Nodes that exist aren't added again.
        try await store.write { change in
            try change.insertEdge(edge(1, 2, 3))
            try change.setData(.inline(Data("ho".utf8)), of: node(1))
        }
        let third = try #require(LogOperation.decode(try await store.ownChanges()[2]).valid)
        #expect(third.actions == [
            .addEdge(edge(1, 2, 3)),
            .setData(node(1), .inline(Data("ho".utf8)), replaces: [.other(id(bytes), 3)]),
        ])
    }

    /// What a change makes and removes again is named by its place in the
    /// change, and leaves nothing.
    @Test func removingWhatTheChangeAdded() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b"))
        try await a.write { try $0.setData(.inline(Data("1".utf8)), of: node(1)) }
        let first = id(try await a.ownChanges()[0])
        try await a.write { change in
            try change.setData(.inline(Data("2".utf8)), of: node(1))
            try change.setData(.inline(Data("3".utf8)), of: node(1))
            try change.addNode(node(1))
            _ = try change.deleteNode(node(1))
        }
        #expect(LogOperation.decode(try await a.ownChanges()[1]).valid?.actions == [
            .setData(node(1), .inline(Data("2".utf8)), replaces: [.other(first, 1)]),
            .setData(node(1), .inline(Data("3".utf8)), replaces: [.own(0)]),
            .addNode(node(1), created: nil),
            .removeNode(node(1), removed: [.own(2), .other(first, 0)]),
            .setData(node(1), .deleted, replaces: [.own(1)]),
        ])
        #expect(try await a.count("tombstone") == 0)
        try await b.receive([try await a.ownChanges()[1]])
        // Only the change that hasn't arrived needs tombstones.
        #expect(try await b.count("tombstone") == 2)
        try await b.receiveAll(from: a)
        #expect(try await b.count("tombstone") == 0)
        #expect(try await b.state() == a.state())
        try await a.expectRebuilds()
    }

    /// Two edits that are the same but for their random bytes.
    @Test func equalEditsAreTwoChanges() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b"))
        let device = try await a.deviceID().hex
        try await b.run("UPDATE meta SET value = x'\(device)' WHERE key = 'device_id'")
        for store in [a, b] { try await store.write { try $0.addNode(node(1)) } }
        #expect(try await id(a.ownChanges()[0]) != id(b.ownChanges()[0]))
    }

    /// The sync service can make this device a new one, or write a change, while another program
    /// has the graph open. What that writes under the old id may never reach the bucket.
    @Test func writesAsTheDeviceThatTheGraphHasNow() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.addNode(node(1)) }
        let other = try LogStore(at: store.directory, options: scratch.options)
        try await other.write { try $0.addNode(node(2)) }
        // (as a rejoin does)
        let new = DeviceID.random()
        try await other.run("UPDATE meta SET value = x'\(new.hex)' WHERE key = 'device_id'")
        try await store.write { try $0.addNode(node(3)) }
        let changes = try await store.ownChanges()
        #expect(changes.count == 1)
        #expect(changes.first.flatMap { LogOperation.decode($0).valid?.device } == new)
        #expect(try await store.column("SELECT previous FROM change ORDER BY n")
            == [.null, .integer(1), .integer(2)])
    }

    /// Own changes are on stable storage when `write` returns.
    @Test func ownChangesAreFlushed() async throws {
        let store = try scratch.store("g")
        func settings() async throws -> [SQLValue] {
            try await store.column("PRAGMA synchronous") + store.column("PRAGMA fullfsync")
        }
        try await store.write { try $0.addNode(node(1)) }
        #expect(try await settings() == [.integer(2), .integer(1)])
        try await store.addNotice(.keyNeeded, "x")
        #expect(try await settings() == [.integer(1), .integer(0)])
        try await store.write { try $0.addNode(node(2)) }
        #expect(try await settings() == [.integer(2), .integer(1)])
    }

    @Test func nothingChangedOrFailedWritesNothing() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.insertEdge(edge(1, 2, 3)) }
        let state = try await store.state()
        try await store.write { change throws in
            #expect(try !change.ensureEdge(edge(1, 2, 3)))
            #expect(try !change.ensureNode(node(2)))
            #expect(try !change.removeEdge(edge(3, 2, 1)))
            #expect(try !change.setData(.deleted, of: node(1)))
            #expect(try !change.deleteNode(node(9)))
        }
        struct Failure: Error {}
        await #expect(throws: Failure.self) {
            try await store.write { change in
                try change.deleteNode(node(1))
                throw Failure()
            }
        }
        #expect(try await store.state() == state)
        #expect(try await store.count("change") == 1)
    }

    /// A write of the same content would undo a concurrent edit. In a conflict it is the user's
    /// choice, and has to be written.
    @Test func equalDataIsWrittenOnlyInAConflict() async throws {
        let store = try scratch.store("g")
        let (same, other) = (Data("same".utf8), Data("other".utf8))
        let file = Data(repeating: 1, count: 3_000)
        for (n, bytes) in [(1, same), (2, file)] {
            let content = try store.content(bytes)
            try await store.edit { try $0.setData(content, of: node(n)) }
            let state = try await store.state()
            let seen = SeenVersions(tags: try await store.dataVersions(of: node(n)).map(\.tag))
            for replaced in [nil, seen] {
                try await store.edit { try $0.setData(content, of: node(n), replacing: replaced) }
            }
            #expect(try await store.state() == state)

            try await store.receive(
                [try operation([.setData(node(n), .inline(other), replaces: [])])], at: UInt64(n))
            #expect(try await store.dataVersions(of: node(n)).count == 2)
            try await store.edit { try $0.setData(content, of: node(n)) }
            #expect(try await store.dataVersions(of: node(n)).map(\.content) == [content])
        }
    }

    /// A change that is gone from the log is gone for good, if no other device has it.
    @Test func keepsEveryChange() async throws {
        let store = try scratch.store("g", itemCap: 100)
        func log() async throws -> [[SQLValue]] {
            try await store.rows("SELECT n, id, state, length, bytes FROM change")
                + store.rows("SELECT change, part, bytes FROM change_part")
        }
        func step(_ body: () async throws -> Void) async throws {
            let before = try await log()
            try await body()
            let after = try await log()
            #expect(before.allSatisfy(after.contains))
        }
        try await step {
            try await store.write { change in
                try change.insertEdge(edge(1, 2, 3))
                try change.setData(.inline(Data(count: 300)), of: node(1))
            }
        }
        #expect(try await store.count("change_part") > 0)
        try await step {
            try await store.receive([
                try operation([.setData(node(3), .inline(Data("3".utf8)), replaces: [])]),
                // invalid
                rawOperation([3: .unsigned(1 << 62), 4: .unsigned(1 << 40)]),
            ])
        }
        try await step { try await store.write { try $0.setData(.deleted, of: node(1)) } }
        // nothing is left of what the first ones added
        try await step {
            try await store.write { change in
                for n in 1...3 { try change.deleteNode(node(n)) }
            }
        }
        struct Failure: Error {}
        try await step {
            await #expect(throws: Failure.self) {
                try await store.write { change in
                    try change.addNode(node(4))
                    throw Failure()
                }
            }
        }
        try await step { try await store.write { try $0.addNode(node(4)) } }
        try await step { try await store.rebuildFromLog() }
        #expect(try await store.states() == [3, 3, 4, 3, 3, 3])
    }

    /// Only an add that the user asks for is written again.
    @Test func explicitAddsSurviveRemovals() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b"))
        try await a.write { try $0.insertEdge(edge(1, 2, 3)) }
        try await b.receiveAll(from: a)
        try await a.write { try $0.insertEdge(edge(1, 2, 3)) }
        try await b.write { _ = try $0.removeEdge(edge(1, 2, 3)) }
        #expect(try await b.edges().isEmpty)
        try await b.receiveAll(from: a)
        #expect(try await b.edges() == [edge(1, 2, 3)])
    }

    @Test func deletingANode() async throws {
        let store = try scratch.store("g")
        try await store.write { change in
            for e in [edge(1, 2, 3), edge(3, 1, 4), edge(4, 2, 1), edge(3, 2, 4)] {
                try change.insertEdge(e)
            }
        }
        try await store.write { _ = try $0.deleteNode(node(1)) }
        #expect(try await store.edges() == [edge(3, 2, 4)])
        #expect(try await !store.nodeExists(node(1)))
        #expect(try await store.dataVersions(of: node(1)).isEmpty)
        // Data is deleted with a version of its own, which is enough for the
        // next deletion too.
        try await store.write { try $0.setData(.inline(Data("1".utf8)), of: node(1)) }
        try await store.write { _ = try $0.deleteNode(node(1)) }
        let deletion = try await store.dataVersions(of: node(1))
        #expect(deletion.map(\.content) == [.deleted])
        #expect(try await store.data(of: node(1)) == .none)
        try await store.write { try $0.addNode(node(1)) }
        try await store.write { _ = try $0.deleteNode(node(1)) }
        #expect(try await store.dataVersions(of: node(1)).map(\.tag) == deletion.map(\.tag))
    }

    /// Otherwise a version would stay, and with it the node.
    @Test func deletingANodeInConflict() async throws {
        let store = try scratch.store("g")
        for text in ["one", "two"] {
            try await store.write {
                try $0.setData(
                    .inline(Data(text.utf8)), of: node(1), replacing: SeenVersions(tags: []))
            }
        }
        #expect(try await store.dataVersions(of: node(1)).count == 2)
        try await store.write { _ = try $0.deleteNode(node(1)) }
        #expect(try await store.dataVersions(of: node(1)).map(\.content) == [.deleted])
        #expect(try await !store.nodeExists(node(1)))
    }

    // MARK: Data

    @Test func concurrentDataIsAConflict() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b"))
        try await a.write { try $0.setData(.inline(Data("old".utf8)), of: node(1)) }
        try await b.receiveAll(from: a)
        try await a.write { try $0.setData(.inline(Data("a".utf8)), of: node(1)) }
        try await b.write { _ = try $0.deleteNode(node(1)) }
        try await a.receiveAll(from: b)
        guard case .conflict(let versions) = try await a.data(of: node(1)) else {
            Issue.record("no conflict")
            return
        }
        #expect(Set(versions.map(\.content)) == [.inline(Data("a".utf8)), .deleted])
        #expect(try await a.nodeExists(node(1)))
        // Choosing a version that is there writes one that replaces both.
        try await a.write { change throws in
            #expect(try change.setData(.inline(Data("a".utf8)), of: node(1)))
        }
        #expect(try await a.dataVersions(of: node(1)).count == 1)
        try await b.receiveAll(from: a)
        #expect(try await b.state() == a.state())
    }

    /// The same content written twice is no conflict, whichever version
    /// carries it.
    @Test func equalContentsAreOneValue() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b"))
        let content = Data("same".utf8)
        try await a.write { try $0.setData(.inline(content), of: node(1)) }
        try await b.write {
            try $0.setData(
                .content(hash: ContentHash(of: content), size: 4, inline: nil), of: node(1))
        }
        try await a.receiveAll(from: b)
        #expect(try await a.dataVersions(of: node(1)).count == 2)
        #expect(try await a.data(of: node(1))
            == .content(hash: ContentHash(of: content), size: 4, inline: content))
    }

    /// An edit replaces the versions that the user saw, not one that arrived
    /// while they edited.
    @Test func editsReplaceWhatWasSeen() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.setData(.inline(Data("1".utf8)), of: node(1)) }
        let seen = SeenVersions(tags: try await store.dataVersions(of: node(1)).map(\.tag))
        try await store.write { try $0.setData(.inline(Data("2".utf8)), of: node(1)) }
        try await store.write {
            try $0.setData(.inline(Data("3".utf8)), of: node(1), replacing: seen)
        }
        #expect(try await store.dataVersions(of: node(1)).count == 2)

        // A tag names the same write after a rebuild.
        let conflict = SeenVersions(tags: try await store.dataVersions(of: node(1)).map(\.tag))
        try await store.rebuildFromLog()
        try await store.write {
            try $0.setData(.inline(Data("4".utf8)), of: node(1), replacing: conflict)
        }
        #expect(try await store.dataVersions(of: node(1)).count == 1)
    }

    /// By time, id and index, on every device.
    @Test func orderOfVersions() async throws {
        let store = try scratch.store("g")
        func set(_ text: String) -> LogAction {
            .setData(node(1), .inline(Data(text.utf8)), replaces: [])
        }
        let equal = try (0..<8).map { (try operation(counter: 1, [set("\($0)")]), "\($0)") }
        try await store.receive(
            [try operation(counter: 2, [set("y"), set("x")])] + equal.map(\.0)
                + [try operation(wall: -1, [set("a")])])
        let versions = try await store.dataVersions(of: node(1))
        let texts = ["a"] + equal.sorted { id($0.0) < id($1.0) }.map(\.1) + ["y", "x"]
        #expect(versions.map(\.content) == texts.map { .inline(Data($0.utf8)) })
        #expect(versions.allSatisfy { $0.device == otherDevice })
    }

    @Test func blobs() async throws {
        let store = try scratch.store("g")
        let small = Data(repeating: 1, count: 1_024), large = Data(repeating: 2, count: 3_000_000)
        #expect(try store.content(small) == .inline(small))
        let hash = ContentHash(of: large)
        #expect(try store.content(large) == .content(hash: hash, size: 3_000_000, inline: nil))
        #expect(try store.blobs.read(hash) == large)

        // A damaged file counts as absent, and is replaced.
        try Data("x".utf8).write(to: store.blobs.url(for: hash))
        #expect(try !store.blobs.isIntact(hash))
        #expect(throws: LogStoreError.blobDamaged(hash)) { try store.blobs.read(hash) }
        let file = scratch.root.appending(path: "file")
        try large.write(to: file)
        _ = try store.blobs.store(contentsOf: file)
        #expect(try store.blobs.isIntact(hash))
        #expect(throws: LogStoreError.blobMissing(ContentHash(of: small))) {
            try store.blobs.read(ContentHash(of: small))
        }
        let left = try FileManager.default.contentsOfDirectory(atPath: store.blobs.root.path)
        #expect(left == [String(hash.hex.prefix(2))])
    }

    /// Not even the folder is made, which comes before the first byte of a copy.
    @Test func refusesTooLargeContentBeforeCopyingIt() throws {
        let file = scratch.root.appending(path: "file")
        try Data().write(to: file)
        let size = ContentStore.maximumSize + 1
        // It is sparse, so it takes no space.
        #expect(truncate(file.path, off_t(size)) == 0)
        let blobs = ContentStore(root: scratch.root.appending(path: "blobs"))
        #expect(throws: LogStoreError.blobTooLarge(bytes: size)) {
            try blobs.store(contentsOf: file)
        }
        let mapped = try Data(contentsOf: file, options: .alwaysMapped)
        #expect(throws: LogStoreError.blobTooLarge(bytes: size)) { try blobs.store(mapped) }
        #expect(!FileManager.default.fileExists(atPath: blobs.root.path))
    }

    /// Whoever stored a file may have been killed before it flushed the folder. A folder that
    /// can't be opened for that, but whose files can, shows that it is done.
    @Test func filesThatAreThereAreFlushed() throws {
        let store = try scratch.store("g")
        let data = Data(repeating: 1, count: 2_000)
        _ = try store.content(data)
        let folder = store.blobs.url(for: ContentHash(of: data)).deletingLastPathComponent().path
        #expect(chmod(folder, 0o300) == 0)
        defer { chmod(folder, 0o755) }
        #expect(try store.blobs.isIntact(ContentHash(of: data)))
        #expect(throws: GraphStoreError.fileSystem(path: folder, errno: EACCES)) {
            try store.content(data)
        }
    }

    // MARK: Times

    @Test func times() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b"))
        let start = HLC(wall: 1_760_000_000_000, counter: 0)
        try await a.write(isImport: true) { change in
            try change.addNode(node(1), created: HLC(wall: -1_000, counter: 0))
            try change.addNode(node(2))
            // Later than the import, so it counts as the import's time.
            try change.addNode(node(3), created: HLC(wall: .max, counter: 0))
        }
        #expect(try await a.times(of: node(1))
            == NodeTimes(created: HLC(wall: -1_000, counter: 0), modified: HLC(wall: -1_000, counter: 0)))
        #expect(try await a.times(of: node(2)) == NodeTimes())
        #expect(try await a.times(of: node(3)) == NodeTimes(created: start, modified: start))
        scratch.advance(5)
        // The label isn't touched, and the times outlive the node.
        try await a.write { try $0.insertEdge(edge(1, 2, 4)) }
        try await a.write { _ = try $0.deleteNode(node(4)) }
        let changed = HLC(wall: start.wall + 5, counter: 1)
        #expect(try await a.times(of: node(1)).modified == changed)
        #expect(try await a.times(of: node(2)) == NodeTimes())
        #expect(try await a.times(of: node(4))
            == NodeTimes(created: HLC(wall: start.wall + 5, counter: 0), modified: changed))
        try await b.receiveAll(from: a)
        #expect(try await b.state() == a.state())
    }

    /// The clock is wrong for one edit. The next one is dated right again, but a later date stays.
    @Test(arguments: [false, true]) func timesOfAWrongClock(isAhead: Bool) async throws {
        let store = try scratch.store("g")
        let now = 1_760_000_000_000 as Int64, years = 300_000_000_000 as Int64
        try await store.write { try $0.addNode(node(1)) }
        scratch.advance(isAhead ? years : -years)
        try await store.write {
            try $0.addNode(node(2))
            try $0.insertEdge(edge(1, 9, 2))
        }
        scratch.advance(isAhead ? -years : years)
        let wrong = try await store.times(of: node(2)).created?.wall
        #expect(wrong == (isAhead ? now + years : now - years))
        #expect(try await store.times(of: node(1)).modified?.wall == (isAhead ? wrong : now))
        scratch.advance(5)
        try await store.write { try $0.insertEdge(edge(2, 9, 1)) }
        #expect(try await store.clock().wall == now + 5)
        for n in 1...2 {
            #expect(try await store.times(of: node(n)).modified?.wall == (isAhead ? wrong : now + 5))
        }
        #expect(try await store.times(of: node(2)).created?.wall == wrong)
        try await store.expectRebuilds()
    }

    // MARK: Receiving

    /// A change applies whatever is missing before it, and only once.
    @Test func anyOrder() async throws {
        let store = try scratch.store("g", mode: .synced)
        let first = try operation([.addNode(node(1), created: nil), .addNode(node(2), created: nil)])
        let second = try operation(
            counter: 1, previous: id(first), [.removeNode(node(1), removed: [.other(id(first), 0)])])
        let third = try operation(counter: 2, previous: id(second), [.addNode(node(3), created: nil)])
        try await store.receive([third, second], at: 2)
        #expect(try await store.nodes() == [.origin, node(3)])
        // the third, the second, which it names, and the first
        #expect(try await store.states() == [3, 3, 0])
        #expect(try await store.column("SELECT previous FROM change ORDER BY n")
            == [.integer(2), .integer(3), .null])
        #expect(try await store.count("tombstone") == 1)
        try await store.receive([first])
        #expect(try await store.nodes() == [.origin, node(2), node(3)])
        #expect(try await store.states() == [3, 3, 3])
        #expect(try await store.count("tombstone") == 0)
        #expect(try await store.count("change WHERE not_sent = 1") == 0)
        let (state, clock) = (try await store.state(), try await store.clock())
        try await store.receive([first, second, third])
        #expect(try await store.state() == state)
        #expect(try await store.clock() == clock)
        try await store.expectRebuilds()
    }

    /// What a segment holds is recorded, also of changes that were there.
    @Test func segments() async throws {
        let store = try scratch.store("g", mode: .synced)
        let changes = try (1...3).map { try operation([.addNode(node($0), created: nil)]) }
        #expect(try await store.receive([changes[0], changes[1]]) == .valid)
        try await store.receive([changes[1], changes[2]], from: testDevice(5), at: 4)
        func rows() async throws -> [[SQLValue]] {
            try await store.rows("SELECT n, first, last FROM segment ORDER BY n")
        }
        #expect(try await rows() == [
            [.integer(1), .integer(1), .integer(2)], [.integer(2), .integer(4), .integer(5)],
        ])
        #expect(try await store.rows("SELECT * FROM segment_change") == [
            [.integer(1), .integer(1)], [.integer(1), .integer(2)],
            [.integer(2), .integer(2)], [.integer(2), .integer(3)],
        ])
        // One that holds nothing is read too.
        try await store.receive([], at: 9)
        #expect(try await store.count("segment") == 3)
        // One that is read again keeps its row.
        try await store.receive([changes[0], changes[1]])
        #expect(try await store.count("segment") == 3)
        #expect(try await store.count("segment_change") == 4)
    }

    /// A backlog holds up other writers only for a moment at a time. The segment
    /// counts as read with the last of its changes.
    @Test func aBacklogIsAppliedInSeveralTransactions() async throws {
        let store = try scratch.store("g", mode: .synced)
        let content = Data(count: 100_000)
        let changes = try (1...30).map {
            try operation([.setData(node($0), .inline(content), replaces: [])])
        }
        try await store.run(
            """
            CREATE TRIGGER fail BEFORE INSERT ON node_time WHEN NEW.n = '\(node(25))'
            BEGIN SELECT RAISE(ABORT, 'interrupted'); END
            """)
        await #expect(throws: (any Error).self) { try await store.receive(changes) }
        #expect((10..<25).contains(try await store.count("change WHERE state = 3")))
        #expect(try await store.count("segment") == 0)
        #expect(try await store.count("segment_change") == 0)
        try await store.run("DROP TRIGGER fail")
        try await store.receive(changes)
        #expect(try await store.count("change WHERE state = 3") == 30)
        #expect(try await store.count("segment_change") == 30)
    }

    /// Such a change applies at once, and doesn't move the clock there.
    @Test func changeFromFarAhead() async throws {
        let store = try scratch.store("g")
        let now: Int64 = 1_760_000_000_000
        let ahead = try operation(
            wall: now + 86_400_000,
            [.addNode(node(1), created: nil), .addNode(node(2), created: nil)])
        let next = try operation(
            wall: now + 60_000, previous: id(ahead),
            [.removeNode(node(1), removed: [.other(id(ahead), 0)])])
        try await store.receive([ahead])
        #expect(try await store.clock() == HLC(wall: now, counter: 0))
        try await store.receive([next])
        #expect(try await store.clock() == HLC(wall: now + 60_000, counter: 1))
        #expect(try await store.states() == [3, 3])
        #expect(try await store.nodes() == [.origin, node(2)])
        #expect(try await store.times(of: node(2)).created
            == HLC(wall: now + 86_400_000, counter: 0))
        try await store.expectRebuilds()
    }

    /// A clock that was set back takes the graph's clock with it.
    @Test func ownClockFarAhead() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.addNode(node(1)) }
        scratch.advance(-60_000)
        try await store.write { try $0.addNode(node(2)) }
        #expect(try await store.clock() == HLC(wall: 1_760_000_000_000, counter: 1))
        scratch.advance(-1)
        try await store.write { try $0.addNode(node(3)) }
        #expect(try await store.clock() == HLC(wall: 1_759_999_939_999, counter: 0))
    }

    @Test func clockOfANewGraph() async throws {
        #expect(try await scratch.store("g").clock() == HLC(wall: 0, counter: 0))
    }

    /// The other program writes milliseconds too, and the later time wins.
    @Test func systemClockIsInMilliseconds() {
        let before = Date().timeIntervalSince1970 * 1_000
        let now = Double(LogStore.Options.systemNow())
        #expect(before - 1 <= now && now <= Date().timeIntervalSince1970 * 1_000)
    }

    @Test func clockAtItsEnd() async throws {
        let store = try scratch.store("g")
        scratch.time.withLock { $0 = .max - 1 }
        try await store.run(
            """
            UPDATE meta SET value = 9223372036854775807 WHERE key = 'hlc_wall';
            UPDATE meta SET value = 4294967294 WHERE key = 'hlc_counter'
            """)
        try await store.write { try $0.addNode(node(1)) }
        let state = try await store.state()
        await #expect(throws: LogStoreError.clockAtItsEnd) {
            try await store.write { try $0.addNode(node(2)) }
        }
        #expect(try await store.state() == state)
        // Received changes apply all the same.
        try await store.receive([
            try operation(wall: .max, counter: .max, [.addNode(node(3), created: nil)])
        ])
        #expect(try await store.nodeExists(node(3)))
        #expect(try await store.clock() == HLC(wall: .max - 1, counter: 0))
    }

    /// A change that the database holds, because it wrote it or received it before.
    @Test func changeThatIsHeld() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.addNode(node(1)) }
        let own = try await store.ownChanges()
        let clock = try await store.clock()
        scratch.advance(5)
        try await store.receive(own, from: try await store.deviceID())
        #expect(try await store.clock() == clock)

        let other = try operation(
            wall: 1_760_000_000_500, counter: 3, [.addNode(node(2), created: nil)])
        for position: UInt64 in 1...2 {
            try await store.receive([other], at: position)
            #expect(try await store.clock() == HLC(wall: 1_760_000_000_500, counter: 4))
            scratch.advance(1_000)
        }
        #expect(try await store.states() == [3, 3])
    }

    /// A change that waited for an update of the program moves the clock once it applies.
    @Test func clockAfterAnUpgrade() async throws {
        let store = try scratch.store("g")
        let change = try operation(
            wall: 1_760_000_000_500, counter: 3, [.addNode(node(1), created: nil)])
        try await store.receive([change])
        // As if an older program had received it.
        try await store.run(
            """
            UPDATE change SET state = 2, device = NULL, hlc_wall = NULL, hlc_counter = NULL;
            DELETE FROM node; DELETE FROM node_time;
            UPDATE meta SET value = 1760000000000 WHERE key = 'hlc_wall';
            UPDATE meta SET value = 0 WHERE key = 'hlc_counter'
            """)
        await store.applyChangesThatWaitedForAnUpdate()
        #expect(try await store.states() == [3])
        #expect(try await store.clock() == HLC(wall: 1_760_000_000_500, counter: 4))
    }

    /// The time before a wait for the lock could be before that of a change that another
    /// program wrote meanwhile.
    @Test func timeIsReadUnderTheWriteLock() async throws {
        let store = try scratch.store("g")
        let readings = Mutex(0)
        var options = scratch.options
        options.now = { [scratch, directory = store.directory] in
            readings.withLock { $0 += 1 }
            #expect(throws: GraphStoreError.self) {
                let other = try LogStore.openDatabase(in: directory, create: false)
                try other.execute("PRAGMA busy_timeout = 0; BEGIN IMMEDIATE")
            }
            return scratch.time.withLock { $0 }
        }
        let writer = try LogStore(at: store.directory, options: options)
        try await writer.write { try $0.addNode(node(1)) }
        try await writer.receive([try operation([.addNode(node(2), created: nil)])])
        #expect(readings.withLock { $0 } == 2)
    }

    @Test func zoneOfAChange() async throws {
        // In minutes ahead of UTC, in January and in July of 2026.
        for (name, january, july) in [
            ("UTC", 0, 0), ("Asia/Tokyo", 540, 540), ("America/New_York", -300, -240),
            ("America/St_Johns", -210, -150), ("Asia/Kolkata", 330, 330),
            ("Pacific/Kiritimati", 840, 840),
        ] {
            let zone = try #require(TimeZone(identifier: name))
            #expect(LogStore.Options.minutes(of: zone, at: 1_768_478_400_000) == january)
            #expect(LogStore.Options.minutes(of: zone, at: 1_784_116_800_000) == july)
        }
        // Seconds are dropped.
        for (seconds, minutes) in [(3_599, 59), (-3_599, -59), (-59, 0)] {
            let zone = try #require(TimeZone(secondsFromGMT: seconds))
            #expect(LogStore.Options.minutes(of: zone, at: 0) == minutes)
        }
        // Monrovia was 44 minutes and 30 seconds behind UTC in January 1971.
        let monrovia = try #require(TimeZone(identifier: "Africa/Monrovia"))
        #expect(LogStore.Options.minutes(of: monrovia, at: 32_000_000_000) == -44)

        // It is that of the moment of writing, imports included.
        var options = scratch.options
        options.zone = { $0 < 1_760_000_000_001 ? -240 : -300 }
        let store = try LogStore.create(at: scratch.root.appending(path: "g"), options: options)
        try await store.write { try $0.addNode(node(1)) }
        scratch.advance(1)
        try await store.write(isImport: true) { try $0.addNode(node(2)) }
        let written = try await store.ownChanges().map { LogOperation.decode($0).valid }
        #expect(written.map { $0?.zone } == [-240, -300])
        #expect(written.map { $0?.program } == ["test 1", "test 1"])
    }

    @Test func changesThatWaitForAnUpgrade() async throws {
        let store = try scratch.store("g")
        let known = try operation([.addNode(node(3), created: nil)])
        let newer = [rawOperation([0: .unsigned(2)]), rawOperation([10: .null])]
        try await store.receive(newer + [known])
        #expect(try await store.states() == [2, 2, 3])
        // What it seems to say about itself isn't trusted.
        #expect(try await store.count(
            "change WHERE state = 2 AND device IS NULL AND hlc_wall IS NULL") == 2)
        #expect(try await store.change(id(newer[0])) == newer[0])
        #expect(try await store.notices().map { $0.hasPrefix("upgrade needed: ") } == [true])
        // This program doesn't know more.
        #expect(await store.applyChangesThatWaitedForAnUpdate().devices == [])
        #expect(try await store.states() == [2, 2, 3])
        try await store.expectRebuilds()
    }

    /// As if an older program had received changes that this one knows.
    @Test func afterAnUpgrade() async throws {
        let store = try scratch.store("g")
        let first = try operation([.addNode(node(1), created: nil), .addNode(node(2), created: nil)])
        let invalid = rawOperation([4: .unsigned(1 << 40)])
        let ahead = try operation(
            device: testDevice(5), wall: 1_760_000_060_001, [.addNode(node(4), created: nil)])
        try await store.receive([first, invalid, ahead])
        let state = try await store.state()
        try await store.run(
            """
            UPDATE change SET state = 2, device = NULL, hlc_wall = NULL, hlc_counter = NULL;
            DELETE FROM node; DELETE FROM node_time
            """)
        let settled = await store.applyChangesThatWaitedForAnUpdate()
        #expect(settled.devices == [otherDevice, testDevice(5)])
        #expect(settled.errors.isEmpty)
        #expect(try await store.state() == state)
    }

    /// On iOS, the engine and what is on the screen use the same store.
    @Test(.timeLimit(.minutes(1))) func announcesWhatIsReceived() async throws {
        let store = try scratch.store("g")
        var changes = await store.changes().makeAsyncIterator()
        try await store.receive([try operation([.addNode(node(1), created: nil)])])
        await changes.next()
        #expect(try await store.nodes() == [.origin, node(1)])
    }

    /// Its state and the notice about it are news too.
    @Test(.timeLimit(.minutes(1))) func announcesAChangeThatTurnsOutInvalid() async throws {
        let store = try scratch.store("g")
        try await store.receive([rawOperation([4: .unsigned(1 << 40)])])
        try await store.run("UPDATE change SET state = 2; DELETE FROM sync_state WHERE key = 'notices'")
        var changes = await store.changes().makeAsyncIterator()
        #expect(await store.applyChangesThatWaitedForAnUpdate().devices == [])
        await changes.next()
        #expect(try await store.notices().count == 1)
    }

    /// A stream of changes that has ended, and what another program announces, hold the store for
    /// nothing: its database closes when the one who has the store lets go of it, and not later
    /// in a task that nobody waits for.
    @Test func followersDoNotHoldTheStore() async throws {
        struct Held { weak var store: LogStore? }
        var store: LogStore? = try scratch.store("g")
        let held = Held(store: store)
        let ended = await store!.changes()
        let follower = Task { for await _ in ended {} }
        follower.cancel()
        await follower.value
        let kept = await store!.changes()
        DarwinNotification.post()
        store = nil
        #expect(held.store == nil)
        withExtendedLifetime(kept) {}
    }

    /// Followers end while a change is announced to them, and neither waits for the other for
    /// good.
    @Test(.timeLimit(.minutes(1))) func followersEndWhileAChangeIsAnnounced() async throws {
        let store = try scratch.store("g")
        for _ in 0..<100 {
            var followers = [Task<Void, Never>]()
            for _ in 0..<50 {
                let changes = await store.changes()
                followers.append(Task { for await _ in changes {} })
            }
            let announcing = Task { for _ in 0..<20 { await store.announceChange() } }
            for follower in followers { follower.cancel() }
            await announcing.value
            for follower in followers { await follower.value }
        }
    }

    /// A removal arrives before what it removes, which waits for an update meanwhile.
    @Test func removalBeforeAnAddThatWaits() async throws {
        let add = try operation([
            .addNode(node(1), created: nil), .addNode(node(2), created: nil),
            .addEdge(edge(1, 2, 2)), .setData(node(1), .inline(Data("a".utf8)), replaces: []),
        ])
        let removal = try operation(device: testDevice(5), wall: 1_760_000_000_001, [
            .removeEdge(edge(1, 2, 2), removed: [.other(id(add), 2)]),
            .setData(node(1), .deleted, replaces: [.other(id(add), 3)]),
            .removeNode(node(1), removed: [.other(id(add), 0)]),
        ])
        let expected = try scratch.store("expected")
        try await expected.receive([add])
        try await expected.receive([removal])
        let state = try await expected.state()
        #expect(try await expected.nodes() == [.origin, node(2)])

        for removalIsFirst in [true, false] {
            let store = try scratch.store("g \(removalIsFirst)")
            if removalIsFirst { try await store.receive([removal]) }
            // As if this program didn't know the change when it arrived.
            let tables = ["node", "node_time", "edge", "data", "tombstone"]
            for table in tables {
                try await store.run("CREATE TABLE kept_\(table) AS SELECT * FROM \(table)")
            }
            try await store.receive([add])
            try await store.run(
                """
                UPDATE change SET state = 2, device = NULL, hlc_wall = NULL, hlc_counter = NULL
                WHERE id = x'\(id(add).hex)'
                """)
            for table in tables {
                try await store.run(
                    """
                    DELETE FROM \(table); INSERT INTO \(table) SELECT * FROM kept_\(table);
                    DROP TABLE kept_\(table)
                    """)
            }
            if !removalIsFirst { try await store.receive([removal]) }
            #expect(await store.applyChangesThatWaitedForAnUpdate().errors.isEmpty)
            #expect(try await store.state() == state)
        }
    }

    /// One change that can't be read doesn't hold up the others.
    @Test func goesOnAfterADamagedChange() async throws {
        let store = try scratch.store("g")
        let changes = try (1...3).map { try operation([.addNode(node($0), created: nil)]) }
        try await store.receive(changes)
        let state = try await store.state()
        try await store.run(
            """
            UPDATE change SET state = 2; DELETE FROM node; DELETE FROM node_time;
            UPDATE change SET bytes = zeroblob(length) WHERE n = 1
            """)
        let settled = await store.applyChangesThatWaitedForAnUpdate()
        #expect(settled.errors.map { $0 as? LogStoreError } == [.damagedChange(id(changes[0]).hex)])
        #expect(settled.devices == [otherDevice])
        #expect(try await store.states() == [2, 3, 3])
        #expect(try await store.nodes() == [.origin, node(2), node(3)])
        try await store.run("UPDATE change SET bytes = x'\(changes[0].hexString)' WHERE n = 1")
        #expect(await store.applyChangesThatWaitedForAnUpdate().errors.isEmpty)
        #expect(try await store.state() == state)
    }

    /// A pass that ends early still says whose changes applied before.
    @Test func devicesOfAPassThatFails() async throws {
        let store = try scratch.store("g")
        let content = Data(count: 600_000)
        for device in [testDevice(5), testDevice(6)] {
            try await store.receive([
                try operation(device: device, [.setData(node(1), .inline(content), replaces: [])])
            ])
        }
        try await store.run(
            """
            UPDATE change SET state = 2; DELETE FROM data;
            CREATE TRIGGER fail BEFORE INSERT ON data WHEN NEW.change = 2
            BEGIN SELECT RAISE(ROLLBACK, 'the disk failed'); END
            """)
        let settled = await store.applyChangesThatWaitedForAnUpdate()
        #expect(settled.devices == [testDevice(5)])
        #expect(settled.errors.count == 1)
        #expect(try await store.states() == [3, 2])
    }

    /// A change that fails half-way leaves nothing of itself.
    @Test func undoesOnlyTheChangeThatFails() async throws {
        let store = try scratch.store("g")
        try await store.receive(try [1, 2, 3].map {
            try operation([.addNode(node($0), created: nil), .addEdge(edge($0, 7, 8))])
        })
        try await store.run(
            """
            UPDATE change SET state = 2; DELETE FROM node; DELETE FROM edge; DELETE FROM node_time;
            CREATE TRIGGER fail BEFORE INSERT ON edge WHEN NEW.change = 2
            BEGIN SELECT RAISE(ABORT, 'no'); END
            """)
        #expect(await store.applyChangesThatWaitedForAnUpdate().errors.count == 1)
        #expect(try await store.states() == [3, 2, 3])
        #expect(try await store.column("SELECT change FROM node ORDER BY change")
            == [.integer(1), .integer(3)])
    }

    @Test func lackOfSpace() async throws {
        let space = Mutex<Int64>(1_000)
        var options = scratch.options
        options.itemCap = 200
        options.availableSpace = { _ in space.withLock { $0 } }
        let store = try LogStore.create(
            at: scratch.root.appending(path: "g"), graph: testGraph, options: options)
        let large = try operation(
            [.setData(node(2), .inline(Data(count: 150)), replaces: []), .addNode(node(3), created: nil)]
                + (10..<20).map { .addNode(node($0), created: nil) })
        try await store.receive([
            try operation([.addNode(node(1), created: nil)]), large,
            try operation([.addNode(node(4), created: nil)]),
        ])
        #expect(try await store.states() == [3, 1, 3])
        // It comes again in another segment, and is here already.
        try await store.receive([large], at: 4)
        #expect(try await store.states() == [3, 1, 3])
        #expect(try await store.syncStatus().pending == 1)
        let settled = await store.applyPendingChanges()
        #expect(settled.errors.map { $0 as? LogStoreError } == [.notEnoughSpace(
            change: Int64(large.count), needed: 12 * Int64(large.count), available: 1_000)])
        space.withLock { $0 = 1_000_000 }
        #expect(await store.applyPendingChanges().errors.isEmpty)
        #expect(try await store.states() == [3, 3, 3])
        #expect(try await store.syncStatus().pending == 0)

        // It runs out after a rebuild has made its checks. The graph can't be
        // written until every change is there again.
        let state = try await store.state()
        let checks = Mutex(0)
        space.withLock { $0 = 1_000_000 }
        options.availableSpace = { _ in
            checks.withLock { $0 += 1; return $0 <= 2 ? 1_000_000 : 1_000 }
        }
        let again = try LogStore(at: store.directory, options: options)
        await #expect(throws: LogStoreError.self) { try await again.rebuildFromLog() }
        #expect(try await store.states() == [3, 1, 3])
        #expect(try await store.maintenance() == .rebuilding)
        try await store.rebuildFromLog()
        #expect(try await store.state() == state)
        #expect(try await store.maintenance() == nil)
    }

    /// A URL keeps what it read once.
    @Test func freeSpaceIsReadAgain() throws {
        let url = scratch.root
        let space = scratch.options.availableSpace
        let before = try #require(space(url))
        let file = scratch.root.appending(path: "file")
        try Data(repeating: 1, count: 64 * 1_024 * 1_024).write(to: file)
        let handle = try FileHandle(forWritingTo: file)
        try handle.synchronize()
        try handle.close()
        #expect(space(url) != before)
    }

    @Test func waitingChangesAreFoundByAnIndex() async throws {
        let store = try scratch.store("g")
        let plan = try await store.rows("EXPLAIN QUERY PLAN " + LogStore.changeToSettle)
        #expect(plan.count == 1)
        #expect(plan[0][3].text?.contains("change_open") == true)
    }

    @Test func invalidChangesApplyAsNothing() async throws {
        let store = try scratch.store("g")
        // Its time is far ahead, and isn't trusted.
        let invalid = rawOperation([3: .unsigned(1 << 62), 4: .unsigned(1 << 40)])
        let withoutDevice = rawOperation([1: .null])
        let removal = try operation([.removeNode(node(1), removed: [.other(id(invalid), 0)])])
        try await store.receive([removal, invalid, withoutDevice])
        #expect(try await store.states() == [3, 4, 4])
        #expect(try await store.column("SELECT device FROM change ORDER BY n")
            == [.blob(otherDevice.bytes), .blob(otherDevice.bytes), .null])
        #expect(try await store.column("SELECT hlc_wall FROM change WHERE state = 4")
            == [.null, .null])
        #expect(try await store.clock() == HLC(wall: 1_760_000_000_000, counter: 1))
        #expect(try await store.change(id(invalid)) == invalid)
        #expect(try await store.count("tombstone") == 0)
        #expect(try await store.notices().map { $0.hasPrefix("invalid change: ") } == [true, true])
        try await store.expectRebuilds()
        // Nor does a tombstone come once it is there.
        try await store.receive(
            [try operation(counter: 7, [.removeNode(node(1), removed: [.other(id(invalid), 3)])])],
            at: 7)
        #expect(try await store.count("tombstone") == 0)
    }

    @Test func invalidSegmentsAndChangesWithoutAnID() async throws {
        let store = try scratch.store("g")
        let good = try operation([.addNode(node(1), created: nil)])
        let segment = LogSegment.encode(
            graph: testGraph, device: otherDevice, positions: 1...1, operations: [good])
        guard case .invalid = try await store.receive(
            segment: ByteSource(segment + [0]), of: otherDevice, positions: 1...1,
            tag: testTag(segment))
        else {
            Issue.record("not refused")
            return
        }
        #expect(try await store.count("change") == 0)
        #expect(try await store.count("segment") == 0)
        try await store.receive([Data([0xa0]), good])
        #expect(try await store.nodeExists(node(1)))
        #expect(try await store.count("change") == 1)
        let notice = try #require(try await store.notices().first)
        #expect(notice.hasPrefix("invalid change: "))
        #expect(notice.contains("ops/v1/\(otherDevice.hex)/"))
    }

    /// A copy of this database can have written to the own log.
    @Test func ownChangesFromTheBucket() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.addNode(node(1)) }
        let own = try await store.ownChanges()
        let state = try await store.state()
        try await store.receive(own, from: try await store.deviceID())
        #expect(try await store.state() == state)
        #expect(try await store.column("SELECT not_sent FROM change") == [.integer(1)])
    }

    /// A new device reads the history before anybody can write.
    @Test func joining() async throws {
        let store = try scratch.store("g", mode: .synced)
        try await store.run("INSERT INTO meta VALUES ('maintenance', 'joining')")
        try await store.receive([try operation([.addNode(node(1), created: nil)])])
        #expect(try await store.nodeExists(node(1)))
        await #expect(throws: GraphStoreError.inMaintenance(.joining)) {
            try await store.write { try $0.addNode(node(2)) }
        }
        await #expect(throws: GraphStoreError.inMaintenance(.joining)) {
            try await store.rebuildFromLog()
        }
    }

    // MARK: Large changes

    /// A change over the item cap is written in rows, and the same bytes come
    /// out of them on both sides.
    @Test func largeChanges() async throws {
        let (a, b) = (try scratch.store("a"), try scratch.store("b", mode: .synced))
        let half = Data((0..<3_000_000).map { UInt8(truncatingIfNeeded: $0) })
        try await a.write(isImport: true) { change in
            for n in 1...3 {
                try change.addNode(node(n), created: HLC(wall: 1, counter: 0))
                try change.setData(.inline(half), of: node(n))
            }
        }
        #expect(try await a.column("SELECT bytes FROM change") == [.null])
        #expect(try await a.column("SELECT part FROM change_part")
            == (0...4).map(SQLValue.integer))
        #expect(try await a.count("change_part WHERE length(bytes) > \(ItemReader.itemCap)") == 0)
        let bytes = try #require(try await a.ownChanges().first)
        #expect(LogOperation.decode(bytes).valid?.actions.count == 6)

        try await b.receive([bytes])
        #expect(try await b.count("change_part") == 3)
        #expect(try await b.state() == a.state())
        #expect(try await b.change(id(bytes)) == bytes)
        try await a.expectRebuilds()
        try await b.expectRebuilds()
    }

    /// A change is large from one byte above the item cap on, for who writes it and for who
    /// receives it.
    @Test func changesAtTheItemCap() async throws {
        let data = DataContent.inline(Data(count: 400))
        let probe = try scratch.store("probe")
        try await probe.write { try $0.setData(data, of: node(1)) }
        let length = try #require(try await probe.ownChanges().first).count
        for cap in [length - 1, length, length + 1] {
            let a = try scratch.store("a\(cap)", itemCap: cap)
            let b = try scratch.store("b\(cap)", mode: .synced, itemCap: cap)
            try await a.write { try $0.setData(data, of: node(1)) }
            try await b.receiveAll(from: a)
            let isLarge = cap < length
            for store in [a, b] {
                #expect(try await store.count("change WHERE length = \(length)") == 1)
                #expect(try await store.count("change WHERE bytes IS NULL") == (isLarge ? 1 : 0))
                #expect(try await (store.count("change_part") > 0) == isLarge)
            }
            #expect(try await b.state() == a.state())
            try await a.expectRebuilds()
            try await b.expectRebuilds()
        }
    }

    /// A program may divide a change into rows as it likes.
    @Test func rowsOfAnySize() async throws {
        let store = try scratch.store("g")
        try await store.write { try $0.setData(.inline(Data(count: 1_000)), of: node(1)) }
        let bytes = try await store.ownChanges()[0]
        try await store.run(
            """
            INSERT INTO change_part SELECT 1, 0, substr(bytes, 1, 1) FROM change;
            INSERT INTO change_part SELECT 1, 4, substr(bytes, 2, 700) FROM change;
            INSERT INTO change_part SELECT 1, 5, substr(bytes, 702) FROM change;
            UPDATE change SET bytes = NULL
            """)
        #expect(try await store.ownChanges() == [bytes])
        try await store.expectRebuilds()
    }

    @Test func tooLargeActions() async throws {
        let store = try scratch.store("g")
        await #expect(throws: OperationLimitError.self) {
            try await store.write {
                try $0.setData(.inline(Data(count: ItemReader.itemCap)), of: node(1))
            }
        }
        #expect(try await store.nodes() == [.origin])
    }

    /// Nobody waits for such a request, so no edit waits behind it and nobody is warned.
    @Test func givesUpInPassing() async throws {
        let made = try scratch.store("g")
        let holder = try connection(to: made)
        try holder.execute("BEGIN IMMEDIATE")
        let longWrite = Announcement(.longWrite, in: made.directory)
        var options = scratch.options
        options.onNotice = { Issue.record("told \($0)") }
        options.betweenTries = {
            Issue.record("waited")
            throw CancellationError()
        }
        let store = try LogStore(at: made.directory, options: options)
        await #expect {
            try await store.requestLookInPassing(unlessWithin: .seconds(30))
        } throws: { "\($0)".contains("database is locked") }
        withExtendedLifetime(longWrite) {}
        try holder.execute("ROLLBACK")
        #expect(try await store.requestLookInPassing(unlessWithin: .seconds(30)))
    }

    /// Whoever waits for the answer waits only so long, also for the database, and no edit waits
    /// behind the request.
    @Test(.timeLimit(.minutes(1))) func asksUntilItsLimit() async throws {
        let made = try scratch.store("g")
        let holder = try connection(to: made)
        try holder.execute("BEGIN IMMEDIATE")
        let longWrite = Announcement(.longWrite, in: made.directory)
        let (tries, tried) = AsyncStream.makeStream(of: Void.self)
        var options = scratch.options
        options.onNotice = { Issue.record("told \($0)") }
        options.betweenTries = {
            #expect(!Announcement.isMade(.waitingEdit, in: made.directory))
            tried.yield()
            try await Task.sleep(for: .milliseconds(1))
        }
        let store = try LogStore(at: made.directory, options: options)
        await #expect { try await store.requestLook(by: .now) } throws: {
            "\($0)".contains("database is locked")
        }
        let request = Task { try await store.requestLook(by: .now + .seconds(100)) }
        var iterator = tries.makeAsyncIterator()
        for _ in 1...3 { await iterator.next() }
        withExtendedLifetime(longWrite) {}
        try holder.execute("ROLLBACK")
        #expect(try await request.value == 1)
    }

    /// A writer that finds the database locked waits if the holder announced
    /// a long write, and fails otherwise.
    @Test(.timeLimit(.minutes(1))) func waitingForALongWrite() async throws {
        let store = try scratch.store("g")
        let holder = try SQLiteConnection(
            path: store.directory.appending(path: LogStore.databaseFileName).path, create: false)
        try holder.execute("BEGIN IMMEDIATE")
        let (waits, continuation) = AsyncStream.makeStream(of: LogStore.Notice.self)
        let tries = Mutex(0)
        var options = scratch.options
        options.onNotice = { continuation.yield($0) }
        options.betweenTries = {
            tries.withLock { $0 += 1 }
            try Task.checkCancellation()
            await Task.yield()
        }
        let writer = try LogStore(at: store.directory, options: options)
        await #expect {
            try await writer.write { try $0.addNode(node(1)) }
        } throws: { "\($0)".contains("database is locked") }
        // Each of these is a wait of 10 ms.
        #expect(tries.withLock { $0 } == 6 * LogStore.triesOfRound - 1)
        let longWrite = try #require(Announcement(.longWrite, in: store.directory))
        var notices = waits.makeAsyncIterator()
        #expect(await notices.next() == .waits(for: .otherChanges))
        #expect(await notices.next() == .waitEnded(for: .otherChanges))
        let interrupted = Task { try await writer.write { try $0.addNode(node(2)) } }
        #expect(await notices.next() == .waits(for: .largeChange))
        interrupted.cancel()
        await #expect(throws: CancellationError.self) { try await interrupted.value }
        #expect(await notices.next() == .waitEnded(for: .largeChange))
        async let written: Void = writer.write { try $0.addNode(node(1)) }
        #expect(await notices.next() == .waits(for: .largeChange))
        try await wait { tries.withLock { $0 >= 30 * LogStore.triesOfRound } }
        try holder.execute("ROLLBACK")
        // It waits for the database only, not for a program that doesn't let the lock go.
        try await written
        withExtendedLifetime(longWrite) {}
        #expect(await notices.next() == .waitEnded(for: .largeChange))
        #expect(try await store.nodeExists(node(1)))
        #expect(try await !store.nodeExists(node(2)))
    }

    /// Who waits for them is to know that they can take long, until others can write.
    @Test(arguments: ["rebuild", "listing"]) func longWorkIsAnnounced(kind: String) async throws {
        let made = try scratch.store("g")
        try await made.write { try $0.addNode(node(1)) }
        let announced = Mutex<[Bool]>([])
        var options = scratch.options
        options.didCommit = { [directory = made.directory] in
            announced.withLock { $0.append(Announcement.isMade(.longWrite, in: directory)) }
        }
        let store = try LogStore(at: made.directory, options: options)
        if kind == "rebuild" {
            try await store.rebuildFromLog()
            // Only what empties the tables is long. The changes are applied in parts.
            #expect(announced.withLock { $0 } == [true, false, false])
        } else {
            try await store.run(
                "INSERT INTO segment (device, first, last, tag) VALUES (x'01', 1, 1, x'02')")
            try await store.prepareListings()
            announced.withLock { $0 = [] }
            _ = try await store.finishListing(1)
            #expect(announced.withLock { $0 } == [true])
        }
        #expect(!Announcement.isMade(.longWrite, in: store.directory))
        #expect(try await store.nodeExists(node(1)))
    }

    /// Whoever looks at the file has the lock for an instant, in which an announcement fails.
    @Test func announcementsAreTriedAgain() async throws {
        let made = try scratch.store("g")
        let (directory, path) = (made.directory, made.directory.appending(path: "long-write.lock").path)
        @Sendable func looking() -> Int32 {
            let file = open(path, O_RDONLY | O_CREAT | O_CLOEXEC, 0o644)
            #expect(flock(file, LOCK_SH | LOCK_NB) == 0)
            return file
        }
        // Closing alone leaves the lock to a process that another test is just starting.
        @Sendable func stopLooking(_ file: Int32) {
            #expect(flock(file, LOCK_UN) == 0)
            #expect(close(file) == 0)
        }
        // Closed only once, since the number can be another test's file right after that.
        let first = Mutex<Int32?>(looking())
        await made.announceLongWrite { first.withLock { $0.take() }.map(stopLooking) }
        #expect(Announcement.isMade(.longWrite, in: directory))

        // Somebody who takes longer holds up nobody, and the next row announces it.
        let isAnnounced = Mutex<[Bool]>([])
        var options = scratch.options
        options.itemCap = 200
        options.didCommit = {
            isAnnounced.withLock { $0.append(Announcement.isMade(.longWrite, in: directory)) }
        }
        // A write ends it.
        try await made.write { try $0.addNode(node(50)) }
        #expect(!Announcement.isMade(.longWrite, in: directory))
        let store = try LogStore(at: directory, options: options)
        try await store.write { change in
            let file = looking()
            for n in 1...20 { try change.addNode(node(n)) }
            stopLooking(file)
            #expect(!Announcement.isMade(.longWrite, in: directory))
            for n in 21...40 { try change.addNode(node(n)) }
        }
        #expect(isAnnounced.withLock { $0 } == [true])
    }

    @Test func warnsOnceOfALargeChange() async throws {
        let notices = Mutex<[LogStore.Notice]>([])
        var options = scratch.options
        options.warningSize = 1_000
        options.onNotice = { notice in notices.withLock { $0.append(notice) } }
        let store = try LogStore.create(
            at: scratch.root.appending(path: "g"), options: options)
        try await store.write { try $0.addNode(node(1)) }
        #expect(notices.withLock { $0 } == [])
        try await store.write { change in for n in 2...200 { try change.addNode(node(n)) } }
        #expect(notices.withLock { $0 } == [.changeIsLarge])
        #expect(try await store.nodeExists(node(200)))
    }

    /// What the change has besides its actions counts too.
    @Test func warnsOfTheWholeSize() async throws {
        let notices = Mutex(0)
        var options = scratch.options
        options.onNotice = { _ in notices.withLock { $0 += 1 } }
        func write(_ name: String) async throws -> Int {
            let store = try LogStore.create(
                at: scratch.root.appending(path: name), options: options)
            try await store.write { try $0.addNode(node(1)) }
            return Int(try await store.syncStatus().logSize)
        }
        let size = try await write("a")
        options.warningSize = size
        #expect(try await write("b") == size)
        #expect(notices.withLock { $0 } == 0)
        options.warningSize = size - 1
        #expect(try await write("c") == size)
        #expect(notices.withLock { $0 } == 1)
    }

    /// By the actions, as soon as they are too large, and by the whole size at the end.
    @Test func refusesTooLargeChanges() async throws {
        #expect(scratch.options.maximumWrittenSize == 536_870_912)
        func store(_ name: String, limit: Int) throws -> LogStore {
            var options = scratch.options
            options.maximumWrittenSize = limit
            return try LogStore.create(at: scratch.root.appending(path: name), options: options)
        }
        let whole = try store("a", limit: .max)
        try await whole.write { try $0.addNode(node(1)) }
        let size = Int(try await whole.syncStatus().logSize)
        try await store("b", limit: size).write { try $0.addNode(node(1)) }

        let tooSmall = try store("c", limit: size - 1)
        let before = try await tooSmall.state()
        await #expect {
            try await tooSmall.write { try $0.addNode(node(1)) }
        } throws: {
            "\($0)".hasPrefix("This change takes \(size) bytes")
                && "\($0)".hasSuffix("(change-too-large)")
        }
        #expect(try await tooSmall.state() == before)

        let tiny = try store("d", limit: 10)
        try await tiny.write { change in
            #expect(throws: OperationLimitError.self) { try change.addNode(node(1)) }
        }
        #expect(try await tiny.count("change") == 0)
    }

    @Test func latestNotices() async throws {
        let store = try scratch.store("g", mode: .synced)
        for n in 1...51 { try await store.addNotice(.fileMissing, "\(n)") }
        try await store.addNotice(.fileMissing, "20")
        #expect(try await store.notices() == (2...51).map { "file missing: \($0)" })
    }

    /// After a restore with a wrong owner, for example, thousands can fail. What one more costs
    /// doesn't grow with them.
    @Test func manyUnusableFiles() async throws {
        let store = try scratch.store("g", mode: .synced)
        try await store.keepAllFiles(true)
        let hashes = (0..<400).map { ContentHash(of: Data("\($0)".utf8)) }
        for hash in hashes { try await store.want(hash) }
        let error = String(repeating: "x", count: 500) + " (unreadable-blob)"
        var costs: [Int] = []
        for hash in hashes { costs.append(try await store.statementsOfFailure(of: hash, error)) }
        #expect(costs.last! <= costs.first!, "\(costs)")
        #expect(costs.max()! < 200, "\(costs)")
        let kept = "SELECT octet_length(value) FROM sync_state WHERE key = 'unusable_files'"
        #expect(try await store.column(kept).first?.int64 ?? 0 < 100_000)
        let notices = try await store.notices()
        #expect(notices.count == 1 && notices[0].contains("no usable copy of at least 100 files that"))
        // No other one is news then.
        _ = try await store.dismissNotices()
        try await store.recordFailure(of: hashes[399], error, isUnusable: true)
        #expect(try await store.notices() == [])
        try await store.fulfil(hashes)
        #expect(try await store.column(kept) == [])
    }

    /// A difference of a few seconds isn't worth a write, unless the warning comes or goes
    /// with it.
    @Test func clockOffsets() async throws {
        let store = try scratch.store("g", mode: .synced)
        let stored: KeyValuePairs<Int64, Int64> = [
            29_000: 29_000, 31_000: 31_000, 33_000: 31_000, 30_000: 30_000, -29_000: -29_000,
            -30_001: -30_001, .min: .min, .max: .max, 0: 0,
        ]
        for (offset, expected) in stored {
            try await store.recordClockOffset(offset)
            #expect(try await store.syncStatus().clockOffset == expected)
        }
    }

    /// The bucket's clock can be the wrong one, so the offset is only shown.
    @Test func clockOffsetStampsNothing() async throws {
        let store = try scratch.store("g", mode: .synced)
        try await store.recordClockOffset(3_600_000)
        try await store.write { try $0.addNode(node(1)) }
        #expect(try await store.clock() == HLC(wall: 1_760_000_000_000, counter: 0))
    }

    // MARK: Uploading

    @Test func preparingSegments() async throws {
        let store = try scratch.store("g", mode: .synced)
        let file = scratch.root.appending(path: "segment")
        let empty = try await store.nextSegment(at: 1, file: file)
        #expect(empty.segment == nil)
        let blob = try store.content(Data(repeating: 1, count: 2_000))
        try await store.write { try $0.setData(blob, of: node(1)) }
        try await store.receive([try operation([.addNode(node(8), created: nil)])])
        try await store.write { change in
            for n in 1...3 {
                try change.setData(
                    .inline(Data(repeating: 9, count: 2 * 1_024 * 1_024)), of: node(n + 1))
            }
        }
        for n in 5...6 { try await store.write { try $0.addNode(node(n)) } }
        let own = try await store.ownChanges()
        let device = try await store.deviceID()

        var last: Int64 = 0
        var next: UInt64 = 5
        var sent: [[Int64]] = []
        while let segment = try await store.nextSegment(after: last, at: next, file: file).segment {
            let content: Data
            switch segment.content {
            case .data(let data): content = data
            case .file(let url): content = try Data(contentsOf: url)
            }
            #expect(segment.positions.lowerBound == next)
            let verdict = try LogSegment.read(
                ByteSource(content), graph: testGraph, device: device,
                positions: segment.positions)
            #expect(verdict == .valid)
            var rest = try LogSegment.Changes(of: ByteSource(content))
            var changes: [Data] = []
            while let bytes = try rest.next() { changes.append(try bytes.read(0..<bytes.count)) }
            // number 2 is the received one
            #expect(changes == segment.changes.map { own[$0 == 1 ? 0 : Int($0) - 2] })
            #expect(segment.blobs == (segment.changes.contains(1) ? [blob.hash!] : []))
            sent.append(segment.changes)
            last = segment.changes.last!
            next = segment.positions.upperBound + 1
        }
        // The large one goes alone.
        #expect(sent == [[1], [3], [4, 5]])
    }

    /// They come in several transactions, and there is one notice for all. While a new device
    /// joins, nobody else can write, so these are larger.
    @Test func manyTinyEntries() async throws {
        let commits = Mutex(0)
        var options = scratch.options
        options.didCommit = { commits.withLock { $0 += 1 } }
        let store = try LogStore.create(
            at: scratch.root.appending(path: "g"), mode: .synced, graph: testGraph,
            isJoining: true, options: options)
        let change = try operation([.addNode(node(1), created: nil)])
        let entries = Array(repeating: Data(), count: 2 * LogStore.batchCount)
        try await store.receive(entries + [change])
        #expect(commits.withLock { $0 } == 3)
        #expect(try await store.nodeExists(node(1)))
        let notices = try await store.notices()
        #expect(notices.count == 1)
        #expect(notices.first?.contains("\(entries.count) changes in ops/v1/") == true)
    }

    /// Applying them again takes several transactions too.
    @Test func manyTinyChanges() async throws {
        let commits = Mutex(0)
        var options = scratch.options
        options.didCommit = { commits.withLock { $0 += 1 } }
        let store = try LogStore.create(
            at: scratch.root.appending(path: "g"), graph: testGraph, options: options)
        try await store.receive(try (0...LogStore.batchCount).map { _ in try operation([]) })
        commits.withLock { $0 = 0 }
        try await store.rebuildFromLog()
        // The first and the last one begin and end it.
        #expect(commits.withLock { $0 } == 4)
    }

    /// Segments that arrive together share transactions only up to the limits, by their size
    /// and by the number of their changes, though none reaches a limit alone.
    @Test(arguments: [
        (segments: 6, changes: 3, bytes: 100_000),
        (segments: 3, changes: LogStore.batchCount * 2 / 5, bytes: 0),
    ])
    func manySmallSegments(segments: Int, changes: Int, bytes: Int) async throws {
        let commits = Mutex(0)
        var options = scratch.options
        options.didCommit = { commits.withLock { $0 += 1 } }
        let store = try LogStore.create(
            at: scratch.root.appending(path: "g"), mode: .synced, graph: testGraph,
            isJoining: true, options: options)
        let actions: [LogAction] =
            bytes == 0 ? [] : [.setData(node(1), .inline(Data(count: bytes)), replaces: [])]
        let opened = try (0..<segments).map { index in
            let first = UInt64(index * changes + 1)
            let positions = first...(first + UInt64(changes) - 1)
            let segment = LogSegment.encode(
                graph: testGraph, device: otherDevice, positions: positions,
                operations: try (0..<changes).map { _ in try operation(actions) })
            #expect(changes < LogStore.batchCount && segment.count < LogStore.batchSize)
            return LogStore.OpenedSegment(
                ByteSource(segment), of: otherDevice, positions: positions, tag: testTag(segment))
        }
        _ = try await store.receive(opened)
        #expect(commits.withLock { $0 } == 2)
        #expect(try await store.count("segment") == segments)
        #expect(try await store.count("change WHERE state = 3") == segments * changes)
    }

    /// Ends with the time limit of the test, too.
    private func wait(until isTrue: () async throws -> Bool) async throws {
        while try await !isTrue() {
            try Task.checkCancellation()
            await Task.yield()
        }
    }

    /// The changes that add so many nodes, from number 1 on.
    private func additions(_ count: Int) throws -> [Data] {
        try (1...count).map { try operation([.addNode(node($0), created: nil)]) }
    }

    private func connection(to store: LogStore) throws -> SQLiteConnection {
        try SQLiteConnection(
            path: store.directory.appending(path: LogStore.databaseFileName).path, create: false)
    }

    /// An edit that waits for the database writes before the next transaction of received
    /// changes, each of which is small.
    @Test func editsBetweenReceivedChanges() async throws {
        let store = try scratch.store("g", mode: .synced)
        let most = LogStore.sharedBatchCount
        #expect(most <= 100 && LogStore.sharedBatchSize <= 128 * 1_024)
        let waiting = Mutex<Announcement?>(nil)
        let before = Mutex<[Int64]>([]), commits = Mutex(0)
        var options = scratch.options
        options.didCommit = { [directory = store.directory] in
            guard commits.withLock({ $0 += 1; return $0 }) < 4 else { return }
            waiting.withLock { $0 = Announcement(.waitingEdit, in: directory) }
        }
        options.betweenTries = { [path = store.directory.appending(path: LogStore.databaseFileName).path] in
            // A process that another test starts at this moment has the descriptor too until it
            // runs its program, and so the lock: then the engine lets go once more.
            guard waiting.withLock({ $0 != nil }) else { return }
            let edit = try SQLiteConnection(path: path, create: false)
            let count = try edit.immediateTransaction {
                try edit.row("SELECT count(*) FROM change")!.int(0)
            }
            before.withLock { $0.append(count) }
            waiting.withLock { $0 = nil }
        }
        let engine = try LogStore(at: store.directory, options: options)
        try await engine.receive(try additions(4 * most))
        #expect(before.withLock { $0 } == [most, 2 * most, 3 * most].map(Int64.init))
        #expect(commits.withLock { $0 } == 4)
    }

    /// Also one that begins to wait while the engine waits too, for the same program.
    @Test(.timeLimit(.minutes(1))) func anEditThatWaitsAfterTheEngineWritesBeforeIt() async throws {
        let made = try scratch.store("g", mode: .synced)
        let holder = try connection(to: made)
        try holder.execute("BEGIN IMMEDIATE")
        let engineTries = Mutex(0), editTries = Mutex(0)
        // After how many tries the engine may try again.
        let mostEngineTries = Mutex(0)
        let mayGoOn = Mutex(false)
        var options = scratch.options
        options.betweenTries = {
            let tries = engineTries.withLock { $0 += 1; return $0 }
            while mostEngineTries.withLock({ $0 < tries }) {
                try Task.checkCancellation()
                await Task.yield()
            }
        }
        let engine = try LogStore(at: made.directory, options: options)
        options.betweenTries = {
            editTries.withLock { $0 += 1 }
            while !mayGoOn.withLock({ $0 }) {
                try Task.checkCancellation()
                await Task.yield()
            }
        }
        let app = try LogStore(at: made.directory, options: options)

        let changes = try additions(1)
        let received = Task { try await engine.receive(changes) }
        try await wait { engineTries.withLock { $0 == 1 } }
        let edit = Task { try await app.write { try $0.addNode(node(2)) } }
        try await wait { editTries.withLock { $0 == 1 } }
        try holder.execute("ROLLBACK")
        mostEngineTries.withLock { $0 = 1 }
        try await wait {
            if engineTries.withLock({ $0 == 2 }) { return true }
            return try await made.count("change") > 0
        }
        #expect(try await made.count("change") == 0)
        mayGoOn.withLock { $0 = true }
        try await edit.value
        mostEngineTries.withLock { $0 = .max }
        _ = try await received.value
        #expect(try await made.count("node") == 2)
    }

    /// Nor does one that never ends, as in a program that was stopped, or many that follow
    /// each other. A long write that has stopped too changes nothing, once others can write.
    @Test(.timeLimit(.minutes(1)), arguments: [false, true])
    func editsDoNotHoldUpReceivedChangesForGood(isLongWriteStopped: Bool) async throws {
        let store = try scratch.store("g", mode: .synced)
        let longWrite = isLongWriteStopped ? Announcement(.longWrite, in: store.directory) : nil
        #expect(Announcement.isMade(.longWrite, in: store.directory) == isLongWriteStopped)
        let tries = Mutex(0)
        var options = scratch.options
        options.betweenTries = {
            guard tries.withLock({ $0 += 1; return $0 }) <= 10 * LogStore.triesOfRound else {
                throw CancellationError()
            }
        }
        let engine = try LogStore(at: store.directory, options: options)
        let waiting = try #require(Announcement(.waitingEdit, in: store.directory))
        let count = 3 * LogStore.sharedBatchCount
        try await engine.receive(try additions(count))
        #expect(try await store.count("node") == count)
        // Each of these is a wait of 10 ms.
        #expect(tries.withLock { $0 } == 3 * LogStore.triesOfRound)
        withExtendedLifetime((waiting, longWrite)) {}
    }

    /// Without telling the user of it. While that runs, the engine begins its two rounds anew:
    /// edits go first again if it ends in the first one, or else after the next transaction.
    @Test(.timeLimit(.minutes(1))) func theEngineWaitsForALongWriteToo() async throws {
        let store = try scratch.store("g", mode: .synced)
        let holder = try connection(to: store)
        try holder.execute("BEGIN IMMEDIATE")
        let longWrite = Mutex(Announcement(.longWrite, in: store.directory))
        #expect(longWrite.withLock { $0 != nil })
        let tries = Mutex(0)
        var options = scratch.options
        options.betweenTries = {
            // It has looked for the long write after 2 rounds and after 4.
            if tries.withLock({ $0 += 1; return $0 }) == 4 * LogStore.triesOfRound + 1 {
                longWrite.withLock { $0 = nil }
            }
        }
        options.onNotice = { Issue.record("told \($0)") }
        let engine = try LogStore(at: store.directory, options: options)
        let change = try additions(1)
        await #expect(throws: GraphStoreError.self) { try await engine.receive(change) }
        #expect(tries.withLock { $0 } == 6 * LogStore.triesOfRound - 1)
    }

    /// While nobody else can write, no edit is waited for: it would only be refused, and may
    /// need this store to end its wait.
    @Test(arguments: [true, false]) func editsDoNotHoldUpARebuildOrAJoin(isJoining: Bool) async throws {
        let tries = Mutex(0)
        var options = scratch.options
        options.betweenTries = { tries.withLock { $0 += 1 } }
        let store = try LogStore.create(
            at: scratch.root.appending(path: "g"), mode: .synced, graph: testGraph,
            isJoining: isJoining, options: options)
        let changes = try additions(3)
        if !isJoining { try await store.receive(changes) }
        let waiting = try #require(Announcement(.waitingEdit, in: store.directory))
        if isJoining {
            try await store.receive(changes)
        } else {
            try await store.rebuildFromLog()
        }
        #expect(tries.withLock { $0 } == 0)
        #expect(try await store.count("change WHERE state = 3") == 3)
        withExtendedLifetime(waiting) {}
    }

    /// The engine stops between two transactions, also while it waits for an edit. What it has
    /// stored stays, and the rest comes the next time.
    @Test(arguments: ["receiving", "waiting", "applying"])
    func receivingCanBeCancelled(kind: String) async throws {
        let store = try scratch.store("g", mode: .synced)
        let most = LogStore.sharedBatchCount
        let changes = try additions(3 * most)
        if kind == "applying" {
            try await store.receive(changes)
            try await store.run("DELETE FROM node")
            try await store.run("UPDATE change SET state = 1")
        }
        let waiting = Mutex<Announcement?>(nil)
        let commits = Mutex(0)
        var options = scratch.options
        options.didCommit = { [directory = store.directory] in
            commits.withLock { $0 += 1 }
            if kind == "waiting" {
                waiting.withLock { $0 = Announcement(.waitingEdit, in: directory) }
            } else {
                withUnsafeCurrentTask { $0?.cancel() }
            }
        }
        options.betweenTries = {
            withUnsafeCurrentTask { $0?.cancel() }
            try Task.checkCancellation()
        }
        let engine = try LogStore(at: store.directory, options: options)
        let work = Task {
            if kind == "applying" {
                let settled = await engine.applyPendingChanges()
                #expect(!settled.isComplete)
                if let error = settled.errors.first { throw error }
            } else {
                try await engine.receive(changes)
            }
        }
        await #expect(throws: CancellationError.self) { try await work.value }
        #expect(commits.withLock { $0 } == 1)
        #expect(try await store.count("change WHERE state = 3") == most)
        #expect(try await store.count("segment") == (kind == "applying" ? 1 : 0))
        waiting.withLock { $0 = nil }
        if kind == "applying" {
            await store.applyPendingChanges()
        } else {
            try await store.receive(changes)
        }
        #expect(try await store.count("change WHERE state = 3") == 3 * most)
        #expect(try await store.count("segment") == 1)
    }

    /// A cancellation counts also if it comes just after the pause between two tries, while the
    /// store does something else. Who doesn't have to wait writes all the same.
    @Test(arguments: ["edit", "engine"]) func whoIsCancelledWhileWaitingWritesNothing(
        writer: String
    ) async throws {
        let made = try scratch.store("g", mode: .synced)
        let holder = try Mutex(connection(to: made))
        try holder.withLock { try $0.execute("BEGIN IMMEDIATE") }
        var options = scratch.options
        options.betweenTries = {
            try holder.withLock { try $0.execute("ROLLBACK") }
            withUnsafeCurrentTask { $0?.cancel() }
        }
        let store = try LogStore(at: made.directory, options: options)
        let change = try additions(1)
        @Sendable func write() async throws {
            if writer == "edit" {
                try await store.write { try $0.addNode(node(1)) }
            } else {
                try await store.receive(change)
            }
        }
        await #expect(throws: CancellationError.self) { try await Task { try await write() }.value }
        #expect(try await made.count("change") == 0)
        try await Task {
            withUnsafeCurrentTask { $0?.cancel() }
            try await write()
        }.value
        #expect(try await made.count("change") == 1)
    }

    /// The time that an edit waits for an earlier one doesn't count.
    @Test(.timeLimit(.minutes(1))) func eachEditHasItsOwnTime() async throws {
        let made = try scratch.store("g")
        let holder = try connection(to: made)
        try holder.execute("BEGIN IMMEDIATE")
        // The second one waits for so long behind the first.
        let behind = LogStore.triesOfRound + 7
        let pauses = Mutex(0), hasFirstEnded = Mutex(false)
        var options = scratch.options
        options.betweenTries = {
            if !EditInTest.isSecond {
                try await wait { pauses.withLock { $0 >= behind } }
            } else if pauses.withLock({ $0 += 1; return $0 }) == behind {
                try await wait { hasFirstEnded.withLock { $0 } }
            }
        }
        let store = try LogStore(at: made.directory, options: options)
        let isFirstWaiting = Mutex(false)
        let first = Task {
            defer { hasFirstEnded.withLock { $0 = true } }
            isFirstWaiting.withLock { $0 = true }
            try await store.write { try $0.addNode(node(1)) }
        }
        try await wait {
            isFirstWaiting.withLock { $0 } && Announcement.isMade(.waitingEdit, in: made.directory)
        }
        let second = EditInTest.$isSecond.withValue(true) {
            Task { try await store.write { try $0.addNode(node(2)) } }
        }
        await #expect(throws: GraphStoreError.self) { try await first.value }
        await #expect(throws: GraphStoreError.self) { try await second.value }
        #expect(pauses.withLock { $0 } == behind + 6 * LogStore.triesOfRound - 1)
    }

    /// Also while another program writes for a moment. Before it has begun, it can be stopped.
    @Test(arguments: [true, false]) func aCancelledRebuildWaits(hasBegun: Bool) async throws {
        let made = try scratch.store("g")
        try await made.receive(try additions(1))
        let holder = try Mutex(connection(to: made))
        @Sendable func block() throws {
            withUnsafeCurrentTask { $0?.cancel() }
            try holder.withLock { try $0.execute("BEGIN IMMEDIATE") }
        }
        let commits = Mutex(0), tries = Mutex(0)
        var options = scratch.options
        options.didCommit = { if commits.withLock({ $0 += 1; return $0 }) == 1 { try block() } }
        options.betweenTries = {
            try Task.checkCancellation()
            if tries.withLock({ $0 += 1; return $0 }) == 3 {
                try holder.withLock { try $0.execute("ROLLBACK") }
            }
        }
        let store = try LogStore(at: made.directory, options: options)
        let rebuild = Task {
            if !hasBegun { try block() }
            try await store.rebuildFromLog()
        }
        if hasBegun {
            try await rebuild.value
            #expect(tries.withLock { $0 } == 3)
        } else {
            await #expect(throws: CancellationError.self) { try await rebuild.value }
            #expect(commits.withLock { $0 } == 0)
        }
        #expect(try await made.maintenance() == nil)
        #expect(try await made.count("change WHERE state = 3") == 1)
    }

    /// Nobody could write while it is half done.
    @Test func aRebuildGoesOnThoughCancelled() async throws {
        let made = try scratch.store("g")
        try await made.receive(try additions(LogStore.batchCount + 1))
        var options = scratch.options
        options.didCommit = { withUnsafeCurrentTask { $0?.cancel() } }
        let store = try LogStore(at: made.directory, options: options)
        _ = try await Task { try await store.rebuildFromLog() }.value
        #expect(try await made.maintenance() == nil)
        #expect(try await made.count("change WHERE state = 3") == LogStore.batchCount + 1)
    }

    /// An edit goes on without its announcement: if an engine was stopped while it looked, or
    /// if the file can't be made.
    @Test(.timeLimit(.minutes(1)), arguments: [true, false])
    func editsThatCannotAnnounceThemselves(isLocked: Bool) async throws {
        let made = try scratch.store("g", mode: .synced)
        try await made.write { try $0.addNode(node(1)) }
        let (directory, holder) = (made.directory, try connection(to: made))
        try holder.execute("BEGIN IMMEDIATE")
        var file: Int32 = -1
        if isLocked {
            file = open(
                directory.appending(path: "waiting-edit.lock").path,
                O_RDWR | O_CREAT | O_CLOEXEC, 0o600)
            #expect(flock(file, LOCK_EX | LOCK_NB) == 0)
        } else {
            #expect(chmod(directory.path, 0o500) == 0)
        }
        defer {
            if isLocked { close(file) } else { chmod(directory.path, 0o700) }
        }
        let (tries, tried) = AsyncStream.makeStream(of: Void.self)
        var options = scratch.options
        options.betweenTries = {
            tried.yield()
            await Task.yield()
        }
        let store = try LogStore(at: directory, options: options)
        let edit = Task { try await store.write { try $0.addNode(node(2)) } }
        var trying = tries.makeAsyncIterator()
        await trying.next()
        // The app can read meanwhile.
        #expect(try await store.count("node") == 1)
        try holder.execute("ROLLBACK")
        try await edit.value
        #expect(try await store.nodeExists(node(2)))
    }

    /// Only an edit says that it waits, and only until it has begun or failed.
    @Test(.timeLimit(.minutes(1))) func editsThatWaitSaySo() async throws {
        let store = try scratch.store("g", mode: .synced)
        let directory = store.directory
        let file = directory.appending(path: "waiting-edit.lock").path
        let holder = try connection(to: store)
        try await store.write { try $0.addNode(node(1)) }
        try holder.execute("BEGIN IMMEDIATE")
        var options = scratch.options
        options.betweenTries = {}
        let hasty = try LogStore(at: directory, options: options)
        await #expect(throws: GraphStoreError.self) { try await hasty.receive(try additions(1)) }
        #expect(!FileManager.default.fileExists(atPath: file))
        await #expect(throws: GraphStoreError.self) {
            try await hasty.write { try $0.addNode(node(3)) }
        }
        #expect(FileManager.default.fileExists(atPath: file))
        #expect(!Announcement.isMade(.waitingEdit, in: directory))

        let edit = Task {
            try await store.write {
                #expect(!Announcement.isMade(.waitingEdit, in: directory))
                try $0.addNode(node(3))
            }
        }
        try await wait { Announcement.isMade(.waitingEdit, in: directory) }
        try holder.execute("ROLLBACK")
        try await edit.value
        #expect(!Announcement.isMade(.waitingEdit, in: directory))
        #expect(try await store.nodeExists(node(3)))
    }

    /// The limit on the size counts what is there already, however small.
    @Test func aLargerEntryAfterAnEmptyOne() async throws {
        let commits = Mutex(0)
        let made = try scratch.store("g", mode: .synced)
        var options = scratch.options
        options.didCommit = { commits.withLock { $0 += 1 } }
        let store = try LogStore(at: made.directory, options: options)
        let content = Data(count: LogStore.sharedBatchSize)
        let large = try operation([.setData(node(1), .inline(content), replaces: [])])
        try await store.receive([Data(), large])
        #expect(commits.withLock { $0 } == 2)
        #expect(try await store.count("change WHERE state = 3") == 1)
    }

    /// While an edit waits, the app can read, and later edits wait their turn, since they may
    /// rely on it. One that the user cancels makes way.
    @Test(.timeLimit(.minutes(1))) func editsKeepTheirOrder() async throws {
        let made = try scratch.store("g", mode: .synced)
        try await made.write { try $0.addNode(node(1)) }
        let holder = try SQLiteConnection(
            path: made.directory.appending(path: LogStore.databaseFileName).path, create: false)
        try holder.execute("BEGIN IMMEDIATE")
        let hasEnded = Mutex(false)
        let (waits, continuation) = AsyncStream.makeStream(of: Void.self)
        var options = scratch.options
        // The first one sleeps through the moment in which the others could begin.
        options.betweenTries = {
            continuation.yield()
            while !hasEnded.withLock({ $0 }) {
                try Task.checkCancellation()
                await Task.yield()
            }
        }
        let store = try LogStore(at: made.directory, options: options)
        var waiting = waits.makeAsyncIterator()
        let order = Mutex<[UInt64]>([])
        let first = Task {
            try await store.write { try $0.addNode(node(2)) }
            order.withLock { $0.append(2) }
        }
        await waiting.next()
        #expect(try await store.count("node") == 1)
        try holder.execute("ROLLBACK")
        let others = Task {
            try await store.write { try $0.addNode(node(3)) }
            order.withLock { $0.append(3) }
        }
        await waiting.next()
        #expect(try await store.count("node") == 1)
        first.cancel()
        await #expect(throws: CancellationError.self) { try await first.value }
        hasEnded.withLock { $0 = true }
        try await others.value
        #expect(order.withLock { $0 } == [3])
        #expect(try await store.nodeExists(node(2)) == false)
        #expect(try await store.nodeExists(node(3)))
    }

    /// Also one without entries after one that takes several transactions.
    @Test func everySegmentIsRecorded() async throws {
        let store = try scratch.store("g", mode: .synced)
        let changes = try (1...3).map { number in
            let content = Data(count: LogStore.batchSize * 2 / 3)
            return try operation([.setData(node(number), .inline(content), replaces: [])])
        }
        _ = try await store.receive([changes, []].enumerated().map { index, changes in
            let first = UInt64(index * 3 + 1)
            let positions = first...(first + UInt64(max(changes.count, 1)) - 1)
            let segment = LogSegment.encode(
                graph: testGraph, device: otherDevice, positions: positions, operations: changes)
            return LogStore.OpenedSegment(
                ByteSource(segment), of: otherDevice, positions: positions, tag: testTag(segment))
        })
        #expect(try await store.count("segment") == 2)
        #expect(try await store.count("change WHERE state = 3") == 3)
    }

    /// What an invalid change names as its previous one doesn't count.
    @Test func lastIDsWithAnInvalidChange() async throws {
        let store = try scratch.store("g", mode: .synced)
        let first = try operation([.addNode(node(1), created: nil)])
        let invalid = rawOperation([2: .bytes(id(first).bytes), 4: .unsigned(1 << 40)])
        try await store.receive([first, invalid])
        #expect(try await store.states() == [3, 4])
        #expect(try await store.lastIDs(keeping: []) == [id(first), id(invalid)])
        let next = try operation(previous: id(first), [])
        try await store.receive([next], at: 3)
        #expect(try await store.lastIDs(keeping: []) == [id(next), id(invalid)])
    }

    /// An own change that isn't valid stays here, and the others go. Those of
    /// other devices go as they are.
    @Test func holdsBackInvalidChanges() async throws {
        let store = try scratch.store("g", mode: .synced)
        let own = try await store.deviceID()
        let invalid = rawOperation([1: .bytes(own.bytes), 4: .unsigned(1 << 40)])
        try await store.receive([
            invalid, rawOperation([4: .unsigned(1 << 40)]), rawOperation([10: .null]),
        ])
        try await store.run("UPDATE change SET not_sent = 1")
        let (segment, heldBack) = try await store.nextSegment(
            at: 1, file: scratch.root.appending(path: "segment"))
        #expect(segment?.changes == [2, 3])
        #expect(heldBack.map(\.name) == [id(invalid).hex])
    }

    /// The others are sent, whichever device wrote the damaged ones.
    @Test func holdsBackDamagedChanges() async throws {
        let store = try scratch.store("g", mode: .synced)
        for n in 1...4 { try await store.write { try $0.addNode(node(n)) } }
        let blob = try store.content(Data(repeating: 1, count: 2_000))
        try await store.write { try $0.setData(blob, of: node(1)) }
        let names = try await store.ownChanges().map { id($0).hex }
        try await store.run(
            """
            UPDATE change SET bytes = zeroblob(length) WHERE n = 1;
            UPDATE change SET length = length + 1 WHERE n = 2;
            UPDATE change SET bytes = NULL, device = zeroblob(16) WHERE n = 3;
            """)
        let file = scratch.root.appending(path: "segment")
        let (segment, heldBack) = try await store.nextSegment(at: 1, file: file)
        #expect(segment?.changes == [4, 5])
        #expect(heldBack.map(\.name) == Array(names[0..<3]))
        #expect(heldBack.allSatisfy { $0.reason.contains("(damaged-change)") })
        let read = try await store.filesInLog(after: 0, through: 5)
        #expect(read.files == [blob.hash!: 5])
        #expect(read.damaged == heldBack.map(\.change))
        #expect(read.next == 5)
        #expect(try await store.filesInLog(after: 5, through: 5).next == nil)

        // Nor do those wait that don't need a file which isn't uploaded yet.
        let (rest, waiting) = try await store.nextSegment(
            after: 3, at: 1, settled: [], file: file)
        #expect(rest?.changes == [4])
        #expect(waiting.map(\.name) == [names[4]])
        #expect(waiting.map(\.change) == [5])
        #expect(waiting.map(\.blobs) == [[blob.hash!]])
        let skipped = try await store.nextSegment(
            after: 3, at: 1, skipping: [5], settled: [], file: file)
        #expect(skipped.segment?.changes == [4])
        #expect(skipped.heldBack == [])

        // The tables still say what a damaged change names, if it is current.
        try await store.run("UPDATE change SET bytes = zeroblob(length) WHERE n = 5")
        let damaged = try await store.filesInLog(after: 4, through: 5)
        #expect(damaged.files == [blob.hash!: 5])
        #expect(damaged.damaged == [5])
    }

    /// What looks like a file's name in a change of an unknown format may be something else.
    @Test func filesOfUnknownChanges() async throws {
        let store = try scratch.store("g", mode: .synced)
        let content = try store.content(Data(repeating: 0x54, count: 2_048))
        var change = try operation([.setData(node(1), content, replaces: [])])
        try await store.receive([change])
        #expect(try await store.filesInLog(after: 0, through: 1).files == [content.hash!: 1])
        // The version of the format, the value of the first key.
        change[change.startIndex + 2] = 2
        try await store.receive([change])
        let found = try await store.filesInLog(after: 1, through: 2)
        #expect(found.hasWaiting)
        #expect(found.files.isEmpty)
    }

    /// Pages that SQLite itself can't read hold up only their change.
    @Test func holdsBackChangesOnCorruptPages() async throws {
        let directory = scratch.root.appending(path: "g")
        try await {
            let store = try scratch.store("g", mode: .synced)
            for byte in UInt8(1)...3 {
                try await store.write {
                    try $0.setData(.inline(Data(repeating: byte, count: 50_000)), of: .origin)
                }
            }
            try await store.run("PRAGMA wal_checkpoint(TRUNCATE)")
        }()
        let file = directory.appending(path: LogStore.databaseFileName)
        var bytes = try Data(contentsOf: file)
        // A page of the second change that names the next one: the `data`
        // table has a second copy, so damage every such page.
        for page in stride(from: 0, to: bytes.count, by: 4_096)
        where bytes[(page + 4)..<(page + 4_096)].allSatisfy({ $0 == 2 }) {
            bytes.replaceSubrange(page..<(page + 4), with: [0x7f, 0xff, 0xff, 0xff])
        }
        try bytes.write(to: file)
        let store = try LogStore(at: directory, options: scratch.options)
        let (segment, heldBack) = try await store.nextSegment(
            at: 1, file: scratch.root.appending(path: "segment"))
        #expect(segment?.changes == [1, 3])
        #expect(heldBack.count == 1)
    }

    // MARK: Rebuilding

    /// An older program doesn't finish the rebuild of a newer one.
    @Test func interruptedRebuildNeedsAnUpgrade() async throws {
        let store = try scratch.store("g")
        for n in 1...3 { try await store.write { try $0.addNode(node(n)) } }
        let newer = rawOperation([10: .null])
        try await store.run(
            """
            DELETE FROM node WHERE change > 1; UPDATE change SET state = 1 WHERE n > 1;
            UPDATE change SET id = x'\(id(newer).hex)', length = \(newer.count),
              bytes = x'\(newer.hexString)' WHERE n = 3;
            INSERT INTO meta VALUES ('maintenance', 'rebuilding')
            """)
        let before = try await store.state()
        await store.expectRefusal(.rebuildNeedsUpgrade(id(newer)), isUnfinished: true)
        #expect(try await store.maintenance() == .rebuilding)
        #expect(try await store.state() == before)
    }

    @Test func rebuildingRefusesADamagedLog() async throws {
        let store = try scratch.store("g")
        for n in 1...3 { try await store.write { try $0.addNode(node(n)) } }
        let changes = try await store.ownChanges()
        let before = try await store.state()
        func refuses(_ error: LogStoreError, _ damage: String) async throws {
            try await store.run("CREATE TEMP TABLE saved AS SELECT * FROM change; \(damage)")
            if case .damagedChange = error {
                await store.expectRefusal(error)
            } else {
                await #expect(throws: error) { try await store.rebuildFromLog() }
            }
            #expect(try await store.maintenance() == nil)
            #expect(try await store.count("node") == 3)
            try await store.run(
                "DELETE FROM change; INSERT INTO change SELECT * FROM saved; DROP TABLE saved")
        }
        try await refuses(
            .damagedChange(id(changes[1]).hex),
            "UPDATE change SET bytes = substr(bytes, 2) WHERE n = 2")
        try await refuses(
            .damagedChange(id(changes[2]).hex),
            "UPDATE change SET bytes = (SELECT bytes FROM change WHERE n = 2), "
                + "length = (SELECT length FROM change WHERE n = 2) WHERE n = 3")
        // As after going back to an older program.
        let newer = rawOperation([10: .null])
        try await refuses(
            .rebuildNeedsUpgrade(id(newer)),
            "UPDATE change SET id = x'\(id(newer).hex)', length = \(newer.count), "
                + "bytes = x'\(newer.map { String(format: "%02x", $0) }.joined())' WHERE n = 2")
        #expect(try await store.state() == before)
        try await store.expectRebuilds()
    }

    /// The check of a long log doesn't hold up writers, so a newer program can add a change right
    /// after it. Emptied without another look, the tables would lose the change's facts.
    @Test(arguments: [false, true]) func rebuildingChecksWhatCameMeanwhile(
        isDamaged: Bool
    ) async throws {
        let newer = rawOperation([10: .null])
        let bytes = isDamaged ? "zeroblob(\(newer.count))" : "x'\(newer.hexString)'"
        let directory = scratch.root.appending(path: "g"), calls = Mutex(0)
        var options = scratch.options
        options.itemCap = 200
        // The check asks for this at its end.
        options.availableSpace = { _ in
            guard calls.withLock({ $0 += 1; return $0 }) == 1 else { return .max }
            do {
                try LogStore.openDatabase(in: directory, create: false).execute(
                    """
                    BEGIN IMMEDIATE;
                    INSERT INTO change (id, state, not_sent, length, bytes)
                    VALUES (x'\(id(newer).hex)', 3, 0, \(newer.count), \(bytes));
                    INSERT INTO node (n, change, idx)
                    VALUES ('\(node(99))', last_insert_rowid(), 0);
                    COMMIT
                    """)
            } catch { Issue.record(error) }
            return .max
        }
        let store = try LogStore.create(at: directory, graph: testGraph, options: options)
        // Large enough for the check to look at the space.
        try await store.write { for n in 1...20 { try $0.addNode(node(n)) } }
        let before = try await store.state().count
        calls.withLock { $0 = 0 }
        if isDamaged {
            await store.expectRefusal(.damagedChange(id(newer).hex))
        } else {
            await #expect(throws: LogStoreError.rebuildNeedsUpgrade(id(newer))) {
                try await store.rebuildFromLog()
            }
        }
        #expect(calls.withLock { $0 } > 0)
        #expect(try await store.maintenance() == nil)
        #expect(try await store.count("node") == 21)
        #expect(try await store.count("node WHERE n = '\(node(99))'") == 1)
        #expect(try await store.state().count > before)
    }

    /// An interrupted rebuild goes on, and nothing else is written before.
    @Test(arguments: [LogStore.Mode.local, .synced])
    func interruptedRebuild(mode: LogStore.Mode) async throws {
        let store = try scratch.store("g", mode: mode)
        for n in 1...3 { try await store.write { try $0.insertEdge(edge(n, 1, 2)) } }
        let before = try await store.state()
        // As it is after the first change of three.
        try await store.run(
            """
            DELETE FROM edge WHERE change > 1; DELETE FROM node WHERE change > 1;
            DELETE FROM node_time WHERE n = '\(node(3))';
            UPDATE change SET state = 1 WHERE n > 1;
            INSERT INTO meta VALUES ('maintenance', 'rebuilding')
            """)
        await #expect(throws: GraphStoreError.inMaintenance(.rebuilding)) {
            try await store.write { try $0.addNode(node(9)) }
        }
        try await store.rebuildFromLog()
        #expect(try await store.state() == before)
        try await store.write { try $0.addNode(node(9)) }
    }
}

/// Tells apart the edits of a test that wait in the same store.
private enum EditInTest {
    @TaskLocal static var isSecond = false
}
