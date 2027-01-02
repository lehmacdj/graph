import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import GraphSync
import Synchronization
import Testing
@testable import GraphLogStore
@testable import SyncService

extension Mac {
    /// The commands that a text prints for a shell, between backticks.
    static func commands(in text: String) -> [String] {
        text.components(separatedBy: "`").enumerated().filter { $0.offset % 2 == 1 }.map(\.element)
    }

    /// The words that a shell makes of a command.
    static func words(of command: String) throws -> [String] {
        let shell = Process(), output = Pipe()
        shell.executableURL = URL(filePath: "/bin/bash")
        shell.arguments = ["-c", "printf '%s\\0' \(command)"]
        shell.standardOutput = output
        try shell.run()
        let data = try output.fileHandleForReading.readToEnd() ?? Data()
        shell.waitUntilExit()
        return data.split(separator: 0, omittingEmptySubsequences: false).dropLast()
            .map { String(decoding: $0, as: UTF8.self) }
    }

    /// Runs a command of `ge sync` as it was printed.
    func follow(_ command: String, answers: [String]? = nil) async throws
        -> (status: Int32, text: String)
    {
        let words = try Self.words(of: command)
        #expect(words.prefix(2) == ["ge", "sync"], "\(command)")
        return try await run(Array(words.dropFirst(2)), answers: answers)
    }
}

extension LogStore {
    func run(_ sql: String) throws { try db.execute(sql) }
    func rows(_ sql: String) throws -> [[SQLValue]] { try db.rows(sql).map(\.values) }
    func column(_ sql: String) throws -> [SQLValue] { try rows(sql).map { $0[0] } }
}

/// `ge sync rebuild --into`, and that what it prints leads back to a synced graph.
@Suite(.timeLimit(.forHangs)) struct RebuildIntoCommandTests {
    @Test func wholeLocalGraph() async throws {
        let mac = Mac()
        let store = try await mac.create("g h")
        let (status, text) = try await mac.run(["rebuild", "g h", "--into", "new one"])
        let (old, new) = (mac.path("g h"), mac.path("new one"))
        #expect(status == 0)
        #expect(text == """
            Reading the log of \(old)
            Made a graph at \(new) of what can be read of \(old): 1 change and 0 files
            Use the graph at \(new) from now on, and don't edit the one at \(old) any more. Keep that \
            directory until `ge '\(new)' -e fsck` finds nothing

            """)
        #expect(try await mac.store("new one").graphID() == store.graphID())
        let again = try await mac.run(["rebuild", "g h", "--into", "new one"])
        #expect(again.status == 1 && again.text.contains("(target-exists)"))
        #expect(try await mac.run(["rebuild", "gone", "--into", "x"]).text
            .contains("(no-graph-directory)"))
    }

    @Test func damagedLocalGraph() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let file = try store.blobs.store(Data("x".utf8))
        guard case .content(let hash, _, _) = file else { return }
        try await store.write { try $0.setData(file, of: try $0.createNode()) }
        try await store.write { _ = try $0.createNode() }
        let ids = try await store.column("SELECT id FROM change ORDER BY n").map { $0.blob! }
        try await store.run(
            """
            UPDATE change SET bytes = zeroblob(9) WHERE n IN (1, 3);
            INSERT INTO edge VALUES (1, 90, 'a', 'b', 'c'), (1, 91, 'a', 'b', 'd');
            INSERT INTO data VALUES (1, 92, 'a', NULL, NULL, x'00');
            DELETE FROM node WHERE change = 3
            """)
        try FileManager.default.removeItem(at: store.blobs.url(for: hash))
        let (status, text) = try await mac.run(["rebuild", "g", "--into", "new"])
        let (old, new) = (mac.path("g"), mac.path("new"))
        #expect(status == 1)
        #expect(text == """
            Reading the log of \(old)
            Made a graph at \(new) of what can be read of \(old): 1 change and 0 files
            2 changes can't be read any more, so what they did is missing in the new graph. The \
            database still has the ids of 2 of them (change-lost)
            These are lost:
              \(ids[0].map { String(format: "%02x", $0) }.joined()) (number 1): it added at least \
            1 node, 2 edges, and 1 version of data, which the tables of the old graph still have
              \(ids[2].map { String(format: "%02x", $0) }.joined()) (number 3): nothing says any more \
            how much it did
            “Getting more out of a damaged log” in cli/docs/sqlite-graphs.md says how SQLite's own \
            program may get out more of them
            Missing in the new graph: 1 file
              \(realPath(store.blobs.url(for: hash).path)): it is missing, and a graph that isn't \
            synced can't get it from anywhere (blob-missing)
            Use the graph at \(new) from now on, and don't edit the one at \(old) any more. Keep that \
            directory until `ge \(new) -e fsck` finds nothing, and as long as you may want what is lost

            """)
    }

    /// The bucket gives back what it has, it gets what only this device had, and the other
    /// devices end with the same graph.
    @Test(arguments: [true, false]) func damagedSyncedGraph(isConfigured: Bool) async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let store = try await mac.create("g")
        for _ in 0..<3 { try await store.write { _ = try $0.createNode() } }
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        try await mac.whileServing {
            // Until then, the marks may not say what the bucket has.
            try await eventually {
                let repair = try await store.rows("SELECT 1 FROM sync_state WHERE key = 'repair'")
                return try await store.unsentChanges().count == 0 && repair.isEmpty
            }
        }
        let graph = try await store.graphID().hex
        for _ in 0..<3 { try await store.write { _ = try $0.createNode() } }
        let device = try await store.deviceID().hex.prefix(6)
        let nodes = try await store.column("SELECT n FROM node ORDER BY n").map { $0.text! }
        let lost = try await store.column("SELECT n FROM node WHERE change = 6")[0].text!
        try await store.run("UPDATE change SET bytes = zeroblob(9) WHERE n IN (2, 6)")
        if !isConfigured { try mac.configuration.change { $0 = ServiceConfiguration() } }

        let (status, text) = try await mac.run(["rebuild", "g", "--into", "new"])
        #expect(status == 1)
        let (old, new) = (mac.path("g"), mac.path("new"))
        #expect(text.contains("These aren't uploaded:\n  "))
        #expect(text.contains(
            "These are uploaded, so the merge brings back what the bucket still has:\n  "))
        let options = mac.remote.joined(separator: " ")
        let region = isConfigured ? "" : " (and --region if the bucket needs another one than auto)"
        #expect(text.hasSuffix("""
            The new graph isn't synced yet. This makes it a device of the graph again, and sends what \
            the bucket lacks:
              `ge sync join --merge \(new) \(graph) \(options)`\(region)
            Don't edit the graph at \(old) any more. Keep that directory until the merge has finished \
            and `ge \(new) -e fsck` finds nothing, and as long as you may want what is lost
            After that, this takes the old directory's device out of the graph:
              `ge sync retire \(new) \(device)`
            If it says device-not-found, the bucket never had that device, and there is nothing to take \
            out

            """), "\(text)")

        let commands = Mac.commands(in: text)
        try await mac.whileServing {
            let merge = try await mac.follow(commands[0], answers: ["y"])
            #expect(merge.status == 0 && merge.text.contains("Merged \(new)"), "\(merge.text)")
            let retire = try await mac.follow(commands[2], answers: ["y"])
            #expect(retire.status == 0, "\(retire.text)")
            #expect(try await mac.run(["join", "--merge", "new", graph, "--yes"] + mac.remote).text
                .contains("(already-that-graph)"))
        }
        let joined = try await other.whileServing {
            try await other.run(["join", "g", graph] + mac.remote)
        }
        #expect(joined.status == 0, "\(joined.text)")
        let kept = nodes.filter { $0 != lost }
        for store in [try mac.store("new"), try other.store("g")] {
            #expect(try await store.column("SELECT n FROM node ORDER BY n").map { $0.text! } == kept)
        }
        #expect(try await other.run(["status", "g"]).text.contains(": retired "))
    }

    /// Nothing says that the old directory can go.
    @Test(arguments: [false, true]) func editedMeanwhile(isSynced: Bool) async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        if isSynced { #expect(try await mac.run(["add", "g"] + mac.remote).status == 0) }
        let database = store.directory.appending(path: "graph.sqlite3").path
        // It is written between the moment that is read and the end.
        let (status, text) = try await mac.run(["rebuild", "g", "--into", "new"], onOutput: { line in
            guard line.hasPrefix("Reading the log") else { return }
            let other = try? SQLiteConnection(path: database, create: false)
            try? other?.execute("INSERT INTO change (state, not_sent) VALUES (0, 0)")
        })
        #expect(status == 1 && text.contains("(changed-meanwhile). Keep the directory \(mac.path("g"))"))
        #expect(!text.contains("until"), "\(text)")
    }

    /// Whatever the old database doesn't say, the text doesn't pretend to know.
    @Test func databaseThatSaysLittle() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        let id = try await store.graphID().hex
        try await store.run("DELETE FROM meta; DELETE FROM sync_state")
        let known = try await mac.run(["rebuild", "g", "--into", "known"])
        #expect(known.status == 0 && known.text.contains(
            "The new one has the id \(id) of the graph that is set up to sync at \(mac.path("g")): "
                + "check that it is this graph before you go on (graph-id-from-settings)"))
        #expect(known.text.contains("`ge sync join --merge \(mac.path("known")) \(id) --endpoint "))
        #expect(!known.text.contains("ge sync retire"))


        // Nothing says that it was synced either.
        try mac.configuration.change { $0 = ServiceConfiguration() }
        let unknown = try await mac.run(["rebuild", "g", "--into", "unknown"])
        #expect(unknown.status == 0 && unknown.text.contains("(new-graph-id)"))
        #expect(!unknown.text.contains("ge sync"))
        try await store.run("INSERT INTO meta VALUES ('mode', 'synced')")
        let synced = try await mac.run(["rebuild", "g", "--into", "synced"])
        #expect(synced.text.contains("which the old database doesn't say"))
        #expect(Mac.commands(in: synced.text) == ["ge \(mac.path("synced")) -e fsck"])
    }

    /// Another graph can have been there before, or the id is damaged. Whichever it is, it can be
    /// merged into the right one.
    @Test(arguments: [true, false]) func databaseThatNamesAnotherGraph(isPossible: Bool) async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        try await store.write { _ = try $0.createNode() }
        let id = try await store.graphID().hex
        let other = String(repeating: isPossible ? "a5" : "00", count: 16)
        try await store.run("UPDATE meta SET value = x'\(other)' WHERE key = 'graph_id'")
        let (status, text) = try await mac.run(["rebuild", "g", "--into", "new"])
        #expect(status == 1)
        #expect(text.contains("""
            The old database says that its graph is \(other), but the graph that is set up to sync at \
            \(mac.path("g")) is \(id). The new one has the id \(isPossible ? other : id)\
            \(isPossible ? "" : ", since no program gives the other"). Find out which it is before \
            you sync it, since that can't be undone. If it is the other, give that id to ge sync join \
            --merge (graph-id-differs)

            """), "\(text)")
        let new = try mac.store("new")
        #expect(try await new.graphID().hex == (isPossible ? other : id))
        let merge = try #require(
            Mac.commands(in: text).first { $0.hasPrefix("ge sync join --merge") })
        try await mac.whileServing {
            let done = try await mac.follow(
                isPossible ? merge.replacing(other, with: id) : merge, answers: ["y"])
            #expect(done.status == 0, "\(done.text)")
            try await eventually { try await new.unsentChanges().count == 0 }
        }
        #expect(try await new.graphID().hex == id)
    }

    /// The bucket has nothing of the graph yet, so there is nothing to merge into.
    @Test func beforeTheFirstSync() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        try await store.write { _ = try $0.createNode() }
        let graph = try await store.graphID().hex
        let (status, text) = try await mac.run(["rebuild", "g", "--into", "new"])
        #expect(status == 0)
        let (old, path) = (mac.path("g"), mac.path("new"))
        #expect(text.hasSuffix("""
            The new graph isn't synced yet, and the old one had uploaded nothing. This syncs the new \
            one instead:
              `ge sync pause \(old)`
              `ge sync add \(path) \(mac.remote.joined(separator: " "))`
            Don't edit the graph at \(old) any more. Keep that directory until everything is uploaded \
            and `ge \(path) -e fsck` finds nothing

            """), "\(text)")
        let commands = Mac.commands(in: text)
        let new = try mac.store("new")
        // Before the service starts, so that the old graph's engine can't be first.
        #expect(try await mac.follow(commands[0]).status == 0)
        try await mac.whileServing {
            let added = try await mac.follow(commands[1], answers: ["y"])
            #expect(added.status == 0, "\(added.text)")
            try await eventually { try await new.unsentChanges().count == 0 }
        }
        let joined = try await other.whileServing {
            try await other.run(["join", "g", graph] + mac.remote)
        }
        #expect(joined.status == 0, "\(joined.text)")
        #expect(try await other.store("g").column("SELECT n FROM node ORDER BY n")
            == new.column("SELECT n FROM node ORDER BY n"))
    }

    /// The page at which something begins that nothing leads to when that page is gone.
    enum LostPage: String, CaseIterable { case ofTheFile, change }

    /// The commands of cli/docs/sqlite-graphs.md, as they are printed there, for a directory that
    /// is given by a link. The original stays as it was.
    @Test(arguments: LostPage.allCases) func wayOfTheDocumentation(lost: LostPage) async throws {
        let mac = Mac(adjust: { $0.storeOptions.itemCap = 2_000 })
        let (page, id, state) = try await {
            _ = try await mac.create("g")
            let store = try LogStore(
                at: mac.root.appending(path: "g"), options: mac.context.storeOptions)
            for n in 0..<50 {
                let file = try store.blobs.store(Data("\(n)".utf8))
                try await store.write { try $0.setData(file, of: try $0.createNode()) }
            }
            try await store.write { change in
                for _ in 0..<300 {
                    try change.setData(
                        .inline(Data(repeating: 65, count: 1_000)), of: try change.createNode())
                }
            }
            #expect(try await store.column("SELECT count(DISTINCT change) FROM change_part") == [.integer(1)])
            _ = try await store.column("PRAGMA wal_checkpoint(TRUNCATE)")
            let page = try await store.rows(
                "SELECT rootpage FROM sqlite_schema WHERE name = '\(lost.rawValue)'").first?[0].int64
            return (page ?? 1, try await store.graphID(), try await store.rows(Self.contents))
        }()
        let file = try FileHandle(forUpdating: URL(filePath: mac.path("g/graph.sqlite3")))
        try file.seek(toOffset: UInt64(page - 1) * 4_096)
        try file.write(contentsOf: Data(count: 4_096))
        try file.close()
        let link = mac.root.appending(path: "a link").path
        try FileManager.default.createSymbolicLink(
            atPath: link, withDestinationPath: mac.path("g"))
        func files() throws -> [String] {
            try FileManager.default.subpathsOfDirectory(atPath: mac.path("g")).sorted()
                .filter { !$0.hasPrefix("graph.sqlite3-") }
        }
        let before = try files()
        #expect(before.count > 50)

        let refused = try await mac.run(["rebuild", "a link", "--into", "x"])
        #expect(refused.status == 1)
        #expect(refused.text.contains("(log-unreadable)") == (lost == .ofTheFile))
        #expect(refused.text.contains(RebuildIntoError.sectionOfDocumentation))

        let (status, text) = try await followDocumentation(mac, link)
        #expect(status == 0 && text.contains(": 52 changes and 50 files"), "\(text)")
        let new = try mac.store("a link-recovered-rebuilt")
        #expect(try await new.graphID() == id)
        #expect(try await new.rows(Self.contents) == state)
        #expect(try files() == before)
    }

    private func followDocumentation(
        _ mac: Mac, _ directory: String
    ) async throws -> (status: Int32, text: String) {
        let url = URL(filePath: #filePath).appending(path: "../../../../../cli/docs/sqlite-graphs.md")
            .standardizedFileURL
        let section = try #require(
            try String(contentsOf: url, encoding: .utf8)
                .components(separatedBy: "### Getting more out of a damaged log\n").last)
        #expect(RebuildIntoError.sectionOfDocumentation.contains("Getting more out of a damaged log"))
        let commands = section.components(separatedBy: "```")[1].split(separator: "\n").dropFirst()
            .map { String($0).replacing("<dir>", with: shellQuoted(directory)) }
        #expect(commands.count == 5)
        for command in commands.dropLast() {
            // The tests of `ge` have this one.
            if command.hasPrefix("ge --new --sqlite ") {
                #expect(command.hasSuffix(" -e ls"))
                let name = URL(filePath: try Mac.words(of: command)[3]).lastPathComponent
                _ = try await mac.create(name)
                continue
            }
            let shell = Process()
            shell.executableURL = URL(filePath: "/bin/bash")
            shell.arguments = ["-c", command]
            try shell.run()
            shell.waitUntilExit()
            #expect(shell.terminationStatus == 0, "\(command)")
        }
        return try await mac.follow(try #require(commands.last))
    }

    enum HighestNumber: CaseIterable { case left, lost, ofAnOlderGraph }

    /// The highest number that a change had, if it is left, says how many are gone. The highest of
    /// those that are found isn't taken for it.
    @Test(arguments: LostPage.allCases, HighestNumber.allCases)
    func documentationWithoutTheLastChanges(lost: LostPage, highest: HighestNumber) async throws {
        let mac = Mac()
        let (pages, gone, all): ([Int64], Int64, Int64) = try await {
            let store = try await mac.create("g")
            for n in 0..<120 {
                try await store.write {
                    try $0.setData(
                        .inline(Data("\(n)".utf8) + Data(repeating: 66, count: 700)),
                        of: try $0.createNode())
                }
            }
            if highest == .ofAnOlderGraph {
                try await store.run(
                    """
                    PRAGMA writable_schema = ON;
                    UPDATE sqlite_schema SET sql = replace(sql, ' AUTOINCREMENT', '');
                    DELETE FROM sqlite_schema WHERE name = 'sqlite_sequence';
                    PRAGMA writable_schema = RESET; VACUUM
                    """)
            }
            _ = try await store.column("PRAGMA wal_checkpoint(TRUNCATE)")
            func root(_ name: String) async throws -> Int64 {
                try await store.column(
                    "SELECT rootpage FROM sqlite_schema WHERE name = '\(name)'")[0].int64!
            }
            let bytes = try Data(contentsOf: store.directory.appending(path: "graph.sqlite3"))
            func number(_ page: Int64, _ place: Range<Int>) -> Int64 {
                bytes[(Int(page - 1) * 4_096 + place.lowerBound)...].prefix(place.count)
                    .reduce(0) { $0 << 8 | Int64($1) }
            }
            // An inner page (5) names the last leaf (13) below it, which says how many rows it has.
            let change = try await root("change")
            let last = number(change, 8..<12)
            #expect(number(change, 0..<1) == 5 && number(last, 0..<1) == 13)
            return (
                [lost == .ofTheFile ? 1 : change, last]
                    + (highest == .lost ? [try await root("sqlite_sequence")] : []),
                number(last, 3..<5), try await store.column("SELECT count(*) FROM change")[0].int64!)
        }()
        let file = try FileHandle(forUpdating: URL(filePath: mac.path("g/graph.sqlite3")))
        for page in pages {
            try file.seek(toOffset: UInt64(page - 1) * 4_096)
            try file.write(contentsOf: Data(count: 4_096))
        }
        try file.close()
        let (status, text) = try await followDocumentation(mac, mac.path("g"))
        #expect(status == 1, "\(text)")
        #expect(text.contains(": \(all - gone) changes and "), "\(text)")
        #expect(text.contains("\(gone) changes can't be read any more") == (highest == .left), "\(text)")
        #expect(text.contains("(losses-unknown)") == (highest != .left), "\(text)")
    }

    private static let contents = "SELECT n, hash, inline FROM data ORDER BY n"

    /// The graph can be saved whatever is wrong with the configuration.
    @Test func brokenConfiguration() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        try FileManager.default.createDirectory(
            at: mac.configuration.url.deletingLastPathComponent(), withIntermediateDirectories: true)
        try Data("x".utf8).write(to: mac.configuration.url)
        #expect(try await mac.run(["rebuild", "g", "--into", "new"]).status == 0)
    }
}
