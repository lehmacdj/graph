import Foundation
import GraphLog
import GraphStore
import GraphSync
import Synchronization
import Testing
@testable import GraphLogStore
@testable import SyncService

/// Each way that a refused rebuild names is followed as it is printed, for each kind of damage and
/// each state of the graph (docs/storage-sync/rebuilding-and-recovery.md, Rebuilding).
@Suite(.timeLimit(.forHangs)) struct DamagedGraphWaysTests {
    enum State: CaseIterable {
        case local, synced, unfinished, paused, retired, notConfigured
    }

    struct Damage: Sendable, CustomTestStringConvertible {
        let testDescription: String
        var sql = ""
        /// The table or index whose first page is damaged.
        var page: String?
        /// The numbers of the changes that nothing on this device has any more.
        var lost: Set<Int64> = []
        /// Whether the engine has all its tables.
        var hasTables = true
        var cure = Cure.never

        /// What has to come before a rebuild that cures it, and whether one does.
        func cured(in state: State) -> (isCured: Bool, first: String?) {
            if state == .unfinished && hasLogOnly || cure == .always { return (true, nil) }
            guard cure == .ifTheBucketIsRead else { return (false, nil) }
            return switch state {
            case .synced: (true, nil)
            case .paused: (true, "resume")
            case .notConfigured: (true, "add")
            case .local, .retired, .unfinished: (false, nil)
            }
        }

        /// Whether nothing is wrong but that the log lacks changes, which stops no rebuild that
        /// has begun.
        var hasLogOnly: Bool { sql.hasPrefix("DELETE FROM change ") }
    }

    /// Whether a rebuild in place cures it.
    enum Cure { case never, always, ifTheBucketIsRead }

    /// Changes 1 to 4 are uploaded, and 5 to 7 aren't. Each makes a node.
    static let damages = [
        Damage(
            testDescription: "a damaged change that is uploaded",
            sql: "UPDATE change SET bytes = zeroblob(length) WHERE n = 2", lost: [2]),
        Damage(
            testDescription: "a damaged change that isn't",
            sql: "UPDATE change SET bytes = zeroblob(length) WHERE n = 6", lost: [6]),
        // A segment names it, and the tables are sound.
        Damage(
            testDescription: "a change that is gone, and that the bucket has",
            sql: "DELETE FROM change WHERE n = 3", lost: [3], cure: .ifTheBucketIsRead),
        Damage(
            testDescription: "a change that is gone, and that isn't uploaded",
            sql: "DELETE FROM change WHERE n = 6", lost: [6]),
        // A rebuild has nothing to do with it. The next complete listing mends it, which a repair
        // begins with.
        Damage(
            testDescription: "a damaged mark of a change that isn't uploaded",
            sql: "UPDATE change SET not_sent = 7 WHERE n = 6", cure: .always),
        Damage(testDescription: "no index of what isn't uploaded", sql: "DROP INDEX change_not_sent"),
        Damage(testDescription: "no index of the edges", sql: "DROP INDEX edge_slo"),
        Damage(testDescription: "a page of the index of what isn't uploaded", page: "change_not_sent"),
        Damage(testDescription: "a page of the index of the ids", page: "sqlite_autoindex_change_1"),
        Damage(testDescription: "a page of the devices", page: "device"),
        // A rebuild meets the change first.
        Damage(
            testDescription: "a damaged change and a page of the nodes",
            sql: "UPDATE change SET bytes = zeroblob(length) WHERE n = 6", page: "node", lost: [6]),
    ]

    struct Graph {
        let mac = Mac()
        /// What each change made.
        var nodes: [Int64: String] = [:]
        var id = ""
    }

    func damaged(_ damage: Damage, _ state: State) async throws -> Graph {
        var graph = Graph()
        let mac = graph.mac
        var page: Int64?
        do {
            let store = try await mac.create("g")
            for _ in 0..<3 { try await store.write { _ = try $0.createNode() } }
            graph.id = try await store.graphID().hex
            if state != .local {
                #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
                try await mac.whileServing {
                    try await eventually { try await store.unsentChanges().count == 0 }
                    if state == .retired {
                        #expect(try await mac.run(["retire", "g"]).status == 0)
                    }
                }
            }
            for _ in 0..<3 { try await store.write { _ = try $0.createNode() } }
            for row in try await store.rows("SELECT change, n FROM node") {
                graph.nodes[row[0].int64!] = row[1].text!
            }
            switch state {
            case .paused: #expect(try await mac.run(["pause", "g"]).status == 0)
            case .notConfigured: try mac.configuration.change { $0 = ServiceConfiguration() }
            case .unfinished:
                try await store.run(
                    """
                    INSERT INTO meta VALUES ('maintenance', 'rebuilding');
                    DELETE FROM node; DELETE FROM node_time; UPDATE change SET state = 1
                    """)
            default: break
            }
            if let name = damage.page {
                page = try await store.column(
                    "SELECT rootpage FROM sqlite_schema WHERE name = '\(name)'")[0].int64!
            }
            try await store.run(damage.sql)
            _ = try await store.column("PRAGMA wal_checkpoint(TRUNCATE)")
        }
        if let page {
            let file = try FileHandle(forUpdating: URL(filePath: mac.path("g/graph.sqlite3")))
            try file.seek(toOffset: UInt64(page - 1) * 4_096)
            try file.write(contentsOf: Data(repeating: 0x5A, count: 4_096))
            try file.close()
        }
        return graph
    }

    /// The nodes that a new device of the graph gets from the bucket.
    func uploaded(_ graph: Graph) async throws -> Set<String> {
        let other = Mac(bucketOf: graph.mac)
        let joined = try await other.whileServing {
            try await other.run(["join", "g", graph.id] + graph.mac.remote)
        }
        #expect(joined.status == 0, "\(joined.text)")
        return try await nodes(try other.store("g"))
    }

    func nodes(_ store: LogStore) async throws -> Set<String> {
        Set(try await store.column("SELECT n FROM node").map { $0.text! })
    }

    /// What is uploaded comes back from the bucket, also where this device has lost it.
    func whole(_ graph: Graph, _ damage: Damage) -> Set<String> {
        Set(graph.nodes.filter { !damage.lost.contains($0.key) || $0.key <= 4 }.values)
    }

    /// Each damage in each state, by whether a rebuild cures it there.
    static func cases(inPlace: Bool) -> [(Damage, State)] {
        damages.flatMap { damage in State.allCases.map { (damage, $0) } }
            .filter { $0.cured(in: $1).isCured == inPlace }
    }

    /// Then no new graph is made, and nothing is named but what has to come first.
    @Test(arguments: cases(inPlace: true)) func inPlace(damage: Damage, state: State) async throws {
        let graph = try await damaged(damage, state)
        let mac = graph.mac
        func rebuild() async throws -> (status: Int32, text: String) {
            try await mac.run(["rebuild", "g"])
        }
        let isRead = state != .local && state != .retired
        if let first = damage.cured(in: state).first {
            let refused = try await rebuild()
            #expect(refused.status == 1 && !refused.text.contains("--into"), "\(refused.text)")
            #expect(Mac.commands(in: refused.text)
                == ["ge sync \(first) \(shellQuoted(mac.path("g")))"], "\(refused.text)")
            try await mac.whileServing {
                let followed = try await mac.follow(Mac.commands(in: refused.text)[0], answers: ["y"])
                #expect(followed.status == 0, "\(followed.text)")
                let rebuilt = try await rebuild()
                #expect(rebuilt.status == 0, "\(rebuilt.text)")
            }
        } else {
            let rebuilt = try await rebuild()
            #expect(rebuilt.status == 0, "\(rebuilt.text)")
            #expect(try await nodes(try mac.store("g")).count == 7 - damage.lost.count)
        }
        guard isRead else { return }
        if state == .paused, damage.cured(in: state).first == nil {
            #expect(try await mac.run(["resume", "g"]).status == 0)
        }
        if state == .notConfigured, damage.cured(in: state).first == nil {
            try await mac.whileServing {
                let added = try await mac.follow(
                    "ge sync add \(shellQuoted(mac.path("g")))", answers: ["y"])
                #expect(added.status == 0, "\(added.text)")
            }
        }
        let store = try mac.store("g")
        try await mac.whileServing {
            if damage.cure == .always {
                let sent = try await mac.follow(
                    "ge sync repair \(shellQuoted(mac.path("g")))", answers: ["y"])
                #expect(sent.status == 0, "\(sent.text)")
            }
            try await eventually {
                let unsent = try await store.unsentChanges().count
                return try await self.nodes(store) == self.whole(graph, damage) && unsent == 0
            }
        }
        #expect(try await uploaded(graph) == whole(graph, damage))
    }

    @Test(arguments: cases(inPlace: false))
    func intoANewDirectory(damage: Damage, state: State) async throws {
        let graph = try await damaged(damage, state)
        let mac = graph.mac
        let refused = try await mac.run(["rebuild", "g"])
        #expect(refused.status == 1, "\(refused.text)")
        let into = try #require(Mac.commands(in: refused.text).first, "\(refused.text)")
        let made = try await mac.follow(into)
        #expect(made.status == (damage.lost.isEmpty ? 0 : 1), "\(made.text)")
        let new = try mac.store("g-rebuilt")
        #expect(try await nodes(new) == Set(
            graph.nodes.filter { !damage.lost.contains($0.key) }.values))
        if state == .local { return }
        let next = Mac.commands(in: made.text)
        try await mac.whileServing {
            let merged = try await mac.follow(next[0], answers: ["y"])
            #expect(merged.status == 0, "\(merged.text)")
            if state != .retired {
                let retired = try await mac.follow(next[2], answers: ["y"])
                #expect(retired.status == 0, "\(retired.text)")
            }
        }
        #expect(try await nodes(new) == whole(graph, damage))
        #expect(try await uploaded(graph) == whole(graph, damage))
    }

    /// Where fsck and the refusal name it. fsck also names what has to come first
    /// (cli/src/DAL/Log/Check.hs).
    @Test(arguments: cases(inPlace: false).filter { $1 != .local && $1 != .unfinished })
    func repairing(damage: Damage, state: State) async throws {
        let graph = try await damaged(damage, state)
        let mac = graph.mac
        let refused = try await mac.run(["rebuild", "g"])
        let repair = "ge sync repair \(shellQuoted(mac.path("g")))"
        let isNamed = Mac.commands(in: refused.text).contains(repair)
        #expect(isNamed == (damage.page == nil && damage.hasTables), "\(refused.text)")
        guard isNamed else { return }
        let first: [State: String] = [
            .paused: "resume", .retired: "rejoin", .notConfigured: "add",
        ]
        try await mac.whileServing {
            for command in (first[state].map { ["ge sync \($0) \(shellQuoted(mac.path("g")))"] } ?? [])
                + [repair]
            {
                let result = try await mac.follow(command, answers: ["y"])
                #expect(result.status == 0, "\(damage) \(state) \(command): \(result.text)")
            }
        }
        #expect(try await uploaded(graph) == whole(graph, damage))
    }

    @Test(arguments: ["graph_id", "device_id", "mode"], [State.local, .synced])
    func missingSetting(key: String, state: State) async throws {
        let damage = Damage(
            testDescription: "no \(key)", sql: "DELETE FROM meta WHERE key = '\(key)'")
        let graph = try await damaged(damage, state)
        let mac = graph.mac
        let refused = try await mac.run(["rebuild", "g"])
        #expect(refused.status == 1 && refused.text.hasSuffix("(invalid-row)\n"), "\(refused.text)")
        #expect(refused.text.contains("Keep the directory"))
        #expect(refused.text.contains("joined again") == (state == .synced && key != "mode"))
        let commands = Mac.commands(in: refused.text)
        #expect(commands.count == 1, "\(refused.text)")
        let made = try await mac.follow(try #require(commands.first))
        #expect(made.status == 0, "\(made.text)")
        let new = try mac.store("g-rebuilt")
        #expect(try await nodes(new) == Set(graph.nodes.values))
        if state == .local { return }
        #expect(try await new.graphID().hex == graph.id)
        try await mac.whileServing {
            let merged = try await mac.follow(Mac.commands(in: made.text)[0], answers: ["y"])
            #expect(merged.status == 0, "\(merged.text)")
        }
        #expect(try await uploaded(graph) == Set(graph.nodes.values))
    }

    /// Only the settings name the bucket then, and no engine runs without this table.
    @Test(arguments: [State.synced, .paused]) func noStateOfTheEngine(state: State) async throws {
        let damage = Damage(
            testDescription: "no state of the engine", sql: "DROP TABLE sync_state",
            hasTables: false)
        try await intoANewDirectory(damage: damage, state: state)
        try await repairing(damage: damage, state: state)
    }

    /// The way that the message about the missing key names, for two devices that each have an edit
    /// which nothing else has.
    @Test func mergesIntoANewGraphWhenEveryKeyIsLost() async throws {
        // a merge waits so long for a last look into the old bucket, which can't succeed here
        let isImpatient = Atomic(false)
        let adjust: @Sendable (inout ServiceContext) -> Void = {
            if isImpatient.load(ordering: .relaxed) { $0.patience = .milliseconds(10) }
        }
        let mac = Mac(adjust: adjust), other = Mac(bucketOf: mac, adjust: adjust)
        let store = try await mac.create("g"), id = try await store.graphID()
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        let joined = try await other.whileServing {
            try await other.run(["join", "g", id.hex] + mac.remote)
        }
        #expect(joined.status == 0, "\(joined.text)")
        for key in await mac.keys.items(of: id).keys { await mac.keys.set(nil, graph: id, id: key) }
        isImpatient.store(true, ordering: .relaxed)
        let copies = [(mac, store), (other, try other.store("g"))]
        for (_, copy) in copies { try await copy.write { _ = try $0.createNode() } }
        let all = try await nodes(store).union(nodes(copies[1].1))
        for (mac, copy) in copies {
            try await mac.whileServing {
                try await eventually { try await mac.run(["status", "g"]).text.contains("(key-needed)") }
            }
            let text = try await mac.run(["status", "g"]).text
            #expect(text.contains("into it with ge sync join --merge, on every device"), "\(text)")
            #expect(try await copy.unsentChanges().count > 0)
        }

        let new = try await mac.create("new"), target = try await new.graphID().hex
        #expect(try await mac.run(["add", "new"] + mac.remote).status == 0)
        try await mac.whileServing {
            try await eventually { try await new.unsentChanges().count == 0 }
            try await other.whileServing {
                for (mac, _) in copies {
                    let merged = try await mac.run(
                        ["join", "--merge", "g", target] + mac.remote, answers: ["y"])
                    // The patience for the look can also end the wait for the rest. The service goes on.
                    #expect(merged.status == 0 || merged.text.contains("(stopped-waiting)"), "\(merged.text)")
                }
                for store in [store, copies[1].1, new] {
                    try await eventually { try await self.nodes(store).isSuperset(of: all) }
                }
            }
        }
    }

    /// The new directory lacks only what isn't uploaded, and the damaged one stays as it is.
    @Test(arguments: damages) func joiningAgainBesideIt(damage: Damage) async throws {
        let graph = try await damaged(damage, .synced)
        let mac = graph.mac
        let joined = try await mac.whileServing {
            try await mac.run(["join", "beside", graph.id] + mac.remote)
        }
        #expect(joined.status == 0, "\(joined.text)")
        let beside = try await nodes(try mac.store("beside"))
        #expect(beside.isSuperset(of: graph.nodes.filter { $0.key <= 4 }.values))
        #expect(beside.isSubset(of: graph.nodes.values))
    }
}
