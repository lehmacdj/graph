import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

/// What can be read of a damaged log makes a new graph
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding).
@Suite struct DamagedLogTests {
    static let itemCap = 2_000
    let scratch: Scratch

    init() throws { scratch = try Scratch() }

    /// The file of a graph with many changes of this device, one of them large, a removal, and
    /// changes of another device that wait, are invalid or are only named.
    struct Original {
        var pages: DatabasePages
        var state: [String]
        var ids: Set<Data>
        /// By their numbers. A change that is only named isn't one of them.
        var idOf: [Int64: Data]
        var roots: [String: Int]
        /// The number of the large change.
        var large: Int64

        func leaves(_ tree: String) -> [Int] {
            pages.tree(from: roots[tree]!).filter { !pages.isInner($0) }
        }

        /// Where the rows on this page begin, in their order.
        func cells(on page: Int) -> [Int] {
            let start = (page - 1) * pages.size
            let header = pages.isInner(page) ? 12 : 8
            return (0..<pages.number(at: start + 3, length: 2)).map {
                start + pages.number(at: start + header + 2 * $0, length: 2)
            }
        }

        /// Where the rows on this page of the log's table begin, by their numbers.
        func rows(on page: Int) -> [Int64: Int] {
            if pages.isInner(page) { return [:] }
            return Dictionary(uniqueKeysWithValues: cells(on: page).map { cell in
                // The length of the row is before its number, both 7 bits to a byte.
                let isLast = { (place: Int) in pages.bytes[place] < 128 }
                let number = (cell...).first(where: isLast)! + 1
                let end = (number...).first(where: isLast)!
                return (pages.bytes[number...end].reduce(0) { $0 << 7 | Int64($1 & 127) }, cell)
            })
        }

        func numbers(on page: Int) -> Set<Int64> { Set(rows(on: page).keys) }

        /// Where the row of this change has its id.
        func id(of number: Int64) -> Int {
            let row = leaves(DamagedLogTests.table).lazy.compactMap { rows(on: $0)[number] }.first!
            return pages.bytes[row...].firstRange(of: idOf[number]!)!.lowerBound
        }

        func idInIndex(of number: Int64) -> Int {
            // In an index, the inner pages have rows too. What isn't in a row is left from before
            // SQLite moved it to another page.
            pages.tree(from: roots[DamagedLogTests.index]!).lazy.flatMap(cells).compactMap { cell in
                pages.bytes[cell...].prefix(24).firstRange(of: idOf[number]!)
            }.first!.lowerBound
        }
    }

    /// In place of an id.
    static let otherID = [UInt8](repeating: 0xA5, count: 16)

    /// As the length of a row, 7 bits to a byte.
    static let twoGiB: [UInt8] = [0x88, 0x80, 0x80, 0x80, 0x00]

    static let table = "change", index = "sqlite_autoindex_change_1"

    /// Making it takes long, so all tests start from the same one.
    private static let small = Task { try await make(count: 300) }
    /// Its log has inner pages below its root.
    private static let large = Task { try await make(count: 1_300) }

    /// - Parameter sql: runs before the file is read.
    func original(
        isLarge: Bool = false, then sql: String = "SELECT 1"
    ) async throws -> Original {
        var original = try await (isLarge ? Self.large : Self.small).value
        let file = try directory("original", of: original.pages).appending(path: "graph.sqlite3")
        do {
            let db = try SQLiteConnection(path: file.path, create: false)
            try db.execute(sql)
            _ = try db.rows("PRAGMA wal_checkpoint(TRUNCATE)")
        }
        original.pages = DatabasePages(bytes: try Data(contentsOf: file))
        return original
    }

    private static func make(count: Int) async throws -> Original {
        let scratch = try Scratch()
        let store = try scratch.store("g", itemCap: itemCap)
        // Two rows fit on a page.
        for n in 0..<count {
            try await store.write {
                try $0.setData(
                    .inline(Data("\(n) ".utf8) + Data(repeating: 65, count: 1_400)), of: node(n))
            }
        }
        try await store.write { change in
            for n in 0..<100 { try change.insertEdge(edge(n, 1, 2)) }
        }
        let large = try await store.column("SELECT max(n) FROM change")[0].int64!
        #expect(try await store.count("change_part WHERE change = \(large)") > 2)
        try await store.write { try $0.removeEdge(edge(3, 1, 2)) }
        let missing = try operation([.addNode(node(8), created: nil)])
        try await store.receive([
            try operation(previous: id(missing), [
                .addNode(node(7), created: nil),
                .removeNode(node(8), removed: [.other(id(missing), 0)]),
            ]),
            rawOperation([10: .null]), rawOperation([4: .unsigned(1 << 40)]),
        ])
        try await store.write { try $0.addNode(node(9)) }
        #expect(Set(try await store.states()) == [0, 2, 3, 4])
        return try await original(of: store, large: large)
    }

    private static func original(of store: LogStore, large: Int64) async throws -> Original {
        let state = try await store.state()
        let rows = try await store.rows("SELECT n, id FROM change WHERE state <> 0")
        _ = try await store.rows("PRAGMA wal_checkpoint(TRUNCATE)")
        let file = store.directory.appending(path: "graph.sqlite3")
        let pages = DatabasePages(bytes: try Data(contentsOf: file))
        let names = [table, index, "change_part", "change_not_sent", "sqlite_sequence"]
        let schema = try await store.rows(
            "SELECT name, rootpage FROM sqlite_schema WHERE rootpage > 0")
        return Original(
            pages: pages, state: state, ids: Set(rows.map { $0[1].blob! }),
            idOf: Dictionary(uniqueKeysWithValues: rows.map { ($0[0].int64!, $0[1].blob!) }),
            roots: Dictionary(
                uniqueKeysWithValues: schema.filter { names.contains($0[0].text!) }
                    .map { ($0[0].text!, Int($0[1].int64!)) }),
            large: large)
    }

    func directory(_ name: String, of pages: DatabasePages) throws -> URL {
        let directory = scratch.root.appending(path: name)
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        try pages.bytes.write(to: directory.appending(path: "graph.sqlite3"))
        return directory
    }

    /// Makes a new graph of the log, and checks that this left the old one as it was. The
    /// connection that reads is the last one to close.
    func taken(
        from directory: URL, _ name: String
    ) async throws -> (store: LogStore, count: Int, losses: LogLosses) {
        func files() -> [Data] {
            ["", "-wal"].map {
                (try? Data(contentsOf: directory.appending(path: "graph.sqlite3\($0)"))) ?? Data()
            }
        }
        let before = files()
        let store = try scratch.store(name, itemCap: Self.itemCap)
        let found = try await store.takeChanges(
            of: try DamagedLog(of: directory, itemCap: Self.itemCap))
        #expect(files() == before)
        #expect(try await store.rows("PRAGMA integrity_check") == [[.text("ok")]])
        return (store, found.count, found.losses)
    }

    struct Damage: Sendable, CustomTestStringConvertible {
        let testDescription: String
        /// It runs before the file is damaged.
        let sql: String
        /// Whether the ids of the lost changes are still known.
        let knowsIDs: Bool
        /// Whether the log needs inner pages below its root.
        let isLarge: Bool
        /// Damages the file, and gives the numbers of the changes that are lost by it.
        let apply: @Sendable (inout Original) -> Set<Int64>

        init(
            _ name: String, sql: String = "SELECT 1", knowsIDs: Bool = true,
            isLarge: Bool = false, 
            _ apply: @escaping @Sendable (inout Original) -> Set<Int64> = { _ in [] }
        ) {
            (testDescription, self.sql, self.apply) = (name, sql, apply)
            (self.knowsIDs, self.isLarge) = (knowsIDs, isLarge)
        }
    }

    private static func bytes(of other: Int, in number: Int) -> String {
        """
        UPDATE change SET bytes = (SELECT bytes FROM change WHERE n = \(other)) WHERE n = \(number)
        """
    }

    static let damages = [
        Damage("nothing"),
        Damage("an id in the table") {
            $0.pages.set(otherID, at: $0.id(of: 100))
            return []
        },
        Damage("an id in the index") {
            $0.pages.set(otherID, at: $0.idInIndex(of: 100))
            return []
        },
        // The next change of the device names it.
        Damage("an id in both") {
            let places = [$0.id(of: 100), $0.idInIndex(of: 100)]
            for place in places { $0.pages.set(otherID, at: place) }
            return []
        },
        // Nothing says any more whether these are the bytes that it had.
        Damage("the newest id in both", knowsIDs: false) {
            let newest = $0.idOf.keys.max()!
            let places = [$0.id(of: newest), $0.idInIndex(of: newest)]
            for place in places { $0.pages.set(otherID, at: place) }
            return [newest]
        },
        // They are still a change, but another one.
        Damage("a byte of a change") {
            $0.pages.set([66], at: $0.id(of: 100) + 500)
            return [100]
        },
        // Each names the one before it.
        Damage("the ids of three changes in a row, in both") { original in
            for number in 100...102 as ClosedRange<Int64> {
                let places = [original.id(of: number), original.idInIndex(of: number)]
                for place in places { original.pages.set(otherID, at: place) }
            }
            return []
        },
        Damage("the bytes of another change", sql: bytes(of: 50, in: 100)) { _ in [100] },
        Damage("all of a later change", sql: bytes(of: 100, in: 50)) {
            $0.pages.set([UInt8]($0.idOf[100]!), at: $0.id(of: 50))
            return [50]
        },
        Damage(
            "nothing in the row of the large change",
            sql: "UPDATE change SET bytes = x'' WHERE n = (SELECT max(change) FROM change_part)"),
        Damage(
            "something in the row of the large change",
            sql: "UPDATE change SET bytes = x'00' WHERE n = (SELECT max(change) FROM change_part)"),
        Damage(
            "all else in the rows",
            sql: """
                UPDATE change SET state = state + 9 WHERE n = 5;
                UPDATE change SET length = 1 WHERE n = 6;
                UPDATE change SET not_sent = 7, device = x'00', hlc_wall = -1 WHERE n = 7;
                UPDATE change SET previous = n + 1 WHERE n = 8;
                UPDATE change SET state = 0 WHERE n = 9
                """),
        Damage("a page of the table") {
            let page = $0.leaves(table)[20], lost = $0.numbers(on: page)
            $0.pages.zero(page)
            return lost
        },
        // What is between them is found by the numbers.
        Damage("two pages of the table, and the index", knowsIDs: false) { original in
            let pages = [20, 120].map { original.leaves(table)[$0] }
            let lost = Set(pages.flatMap(original.numbers))
            for page in pages { original.pages.zero(page) }
            original.pages.zero(original.roots[index]!)
            return lost
        },
        // SQLite calls such a length a lack of memory (SQLITE_NOMEM) if it reads the row before it
        // compares it. No search for the first row passes the last one of the first leaf.
        Damage("the length of a row of the index") {
            $0.pages.set(twoGiB, at: $0.cells(on: $0.leaves(index)[0]).last!)
            return []
        },
        Damage("the length of a row of the index of what isn't sent") {
            $0.pages.set(twoGiB, at: $0.cells(on: $0.leaves("change_not_sent")[0]).last!)
            return []
        },
        // As long as SQLite allows no value to be (SQLITE_TOOBIG)
        Damage("the length of the bytes in a row") { original in
            let row = original.leaves(table).compactMap { original.rows(on: $0)[100] }.first!
            // The length of the row, its number, the length of the header, and the types of all
            // columns and of one more
            original.pages.set(
                [0x8F, 0xFF, 0xFF, 0xFF, 0x7F] + [100]
                    + [16, 0, 44, 9, 9, 0, 0, 0, 0, 0] + [0x8F, 0xFF, 0xFF, 0xFF, 0x7C] + [0],
                at: row)
            return [100]
        },
        // Its parts are in another table, and the index names it.
        Damage("the page with the row of the large change") { original in
            let page = original.leaves(table)
                .first { original.numbers(on: $0).contains(original.large) }!
            let lost = original.numbers(on: page).subtracting([original.large])
            original.pages.zero(page)
            return lost
        },
        Damage("a part of the large change") {
            $0.pages.zero($0.leaves("change_part").last!)
            return [$0.large]
        },
        // As long as before, but a text and no bytes
        Damage("the type of a part of the large change") {
            let row = $0.cells(on: $0.leaves("change_part")[0])[1]
            // After the length of the row come that of the header, and the types of two numbers.
            let start = $0.pages.bytes[row...].firstIndex { $0 < 128 }! + 4
            $0.pages.bytes[$0.pages.bytes[start...].firstIndex { $0 < 128 }!] |= 1
            return [$0.large]
        },
        // A search by its number finds the other row, and only the index says where its parts are.
        Damage("the numbers of the large change and another one, exchanged") { original in
            let rows = original.leaves(table).map { original.rows(on: $0) }
                .first { $0[original.large] != nil }!
            let other = rows.keys.filter { $0 != original.large }.min()!
            let places = [original.large, other].map { number in
                original.pages.bytes[rows[number]!...].firstIndex { $0 < 128 }! + 1
            }
            let numbers = places.map { [UInt8](original.pages.bytes[$0...$0 + 1]) }
            for (place, number) in zip(places, numbers.reversed()) {
                original.pages.set(number, at: place)
            }
            return []
        },
        Damage("a page of the index") {
            $0.pages.zero($0.leaves(index)[1])
            return []
        },
        Damage("an inner page of the table", isLarge: true) { original in
            let root = original.roots[table]!
            let inner = original.pages.tree(from: root)
                .filter { original.pages.isInner($0) && $0 != root }
            #expect(inner.count > 1)
            let lost = Set(original.pages.tree(from: inner[0]).flatMap(original.numbers))
            original.pages.zero(inner[0])
            return lost
        },
        Damage("the list of free pages", sql: "DELETE FROM edge; DELETE FROM data") {
            #expect($0.pages.number(at: 32) > 1)
            $0.pages.zero($0.pages.number(at: 32))
            $0.pages.set([0, 0xFF, 0xFF, 0xFF], at: 32)
            return []
        },
        Damage("no index of what isn't sent", sql: "DROP INDEX change_not_sent"),
        Damage(
            "no tables beside the log",
            sql: """
                DROP TABLE meta; DROP TABLE sync_state; DROP TABLE device; DROP TABLE edge;
                DROP TABLE data
                """),
        Damage(
            "a schema that SQLite can't read",
            sql: """
                PRAGMA writable_schema = ON;
                UPDATE sqlite_schema SET sql = 'CREATE TABLE edge (' WHERE name = 'edge'
                """),
    ]

    @Test(arguments: damages) func readsWhatIsThere(damage: Damage) async throws {
        var original = try await original(isLarge: damage.isLarge, then: damage.sql)
        let lost = damage.apply(&original)
        let directory = try directory("damaged", of: original.pages)
        let (store, count, losses) = try await taken(from: directory, "new")
        #expect(losses.unnamed == 0 && !losses.mayBeMore)
        let found = losses.changes

        #expect(Set(found.map(\.number)) == lost)
        // Nothing says of the row of a change that is only named that it was one.
        let had = lost.filter { original.idOf[$0] != nil }
        for change in found where had.contains(change.number) {
            #expect((change.id?.bytes == original.idOf[change.number]) == damage.knowsIDs)
            #expect(change.isUploaded == nil)
        }
        #expect(count == original.ids.count - had.count)
        let ids = Set(
            try await store.column("SELECT id FROM change WHERE state <> 0").map { $0.blob! })
        #expect(ids == original.ids.subtracting(had.map { original.idOf[$0]! }))
        if lost.isEmpty { #expect(try await store.state() == original.state) }
        #expect(try await store.count("change WHERE state <> 0 AND not_sent <> 1") == 0)
        #expect(try await store.maintenance() == nil)
        if await isRefusedForLosses(directory) { #expect(!losses.isEmpty) }
        // It is a graph like any other.
        try await store.expectRebuilds()
        try await store.write { try $0.addNode(node(10)) }
    }

    private func damaged(
        _ name: String, then sql: String = "SELECT 1"
    ) async throws -> LogStore {
        var original = try await original(then: sql)
        _ = try #require(Self.damages.first { $0.testDescription == name }).apply(&original)
        let directory = try directory("damaged", of: original.pages)
        return try LogStore(at: directory, options: scratch.options)
    }

    @Test func rebuildInPlaceNamesAWrongLength() async throws {
        let store = try await damaged("the length of the bytes in a row")
        let before = try await store.state()
        await #expect {
            try await store.rebuildFromLog()
        } throws: {
            "\($0)".contains(" --into ") && "\($0)".hasSuffix("(damaged-change)")
        }
        #expect(try await store.state() == before)
        #expect(try await store.maintenance() == nil)
    }

    /// It holds up no other.
    @Test func uploadsBesideAWrongLength() async throws {
        let store = try await damaged("the length of the bytes in a row")
        let (segment, heldBack) = try await store.nextSegment(
            after: 98, at: 1, file: scratch.root.appending(path: "segment"))
        #expect(segment != nil && heldBack.map(\.change) == [100])
        #expect(heldBack.allSatisfy { $0.reason.hasSuffix("(damaged-change)") })
    }

    /// The others wait too, and the error says what helps.
    @Test func appliesNothingBesideADamagedPage() async throws {
        // One of them is on the page that is damaged.
        let pending = """
            UPDATE change SET state = 1 WHERE n BETWEEN 30 AND 60;
            DELETE FROM data WHERE change BETWEEN 30 AND 60;
            DELETE FROM node WHERE change BETWEEN 30 AND 60
            """
        let sound = try await original(then: pending)
        for (store, isDamaged) in [
            (try LogStore(at: try directory("sound", of: sound.pages), options: scratch.options), false),
            (try await damaged("a page of the table", then: pending), true),
        ] {
            let settled = await store.applyPendingChanges()
            #expect(settled.isComplete != isDamaged)
            #expect(settled.errors.count == (isDamaged ? 1 : 0))
            #expect(settled.errors.allSatisfy { "\($0)".contains("fsck says what helps") })
            #expect(try await store.count("change WHERE state = 1 AND state IN (1, 2)") == (isDamaged ? 31 : 0))
        }
    }

    /// It is damage of the index, and no lack of memory (SQLITE_NOMEM).
    @Test func unsentIndexWithAWrongLength() async throws {
        // SQLite reads the index only if some are sent.
        let store = try await damaged(
            "the length of a row of the index of what isn't sent",
            then: "UPDATE change SET not_sent = 0 WHERE n = 200")
        for (name, read) in [
            ("unsentChanges", { _ = try await store.unsentChanges() }),
            ("syncStatus", { _ = try await store.syncStatus() }),
            ("exactUnsentCount", { _ = try await store.exactUnsentCount() }),
            ("mendUnsentMarks", { try await store.mendUnsentMarks() }),
        ] as [(String, () async throws -> Void)] {
            await #expect("\(name)") {
                try await read()
            } throws: { "\($0)".contains("(sqlite-error 11: ") }
        }
    }

    @Test func nothingToRead() async throws {
        let original = try await original()
        var pages = original.pages
        pages.zero(1)
        let header = try directory("header", of: pages)
        #expect(throws: GraphStoreError.self) {
            try DamagedLog(of: header, itemCap: Self.itemCap)
        }
        pages = original.pages
        pages.set([9], at: 63)
        let newer = try directory("newer", of: pages)
        #expect(throws: GraphStoreError.newerSchema(found: 9, supported: 4)) {
            try DamagedLog(of: newer, itemCap: Self.itemCap)
        }
    }

    /// Nothing that the log never had comes out, and whatever doesn't is said. The damage is
    /// anywhere in the file: at each run other bytes, or a way to another page.
    @Test func randomDamage() async throws {
        let original = try await original()
        var (whole, unreadable) = (0, 0)
        let runs = 40
        for seed in 0..<runs {
            var random = SeededRandom(state: UInt64(seed))
            var pages = original.pages
            for _ in 0..<Int.random(in: 1...3, using: &random) {
                let page = Int.random(in: 1...pages.count, using: &random)
                if pages.isInner(page), Bool.random(using: &random) {
                    pages.setLastWay(
                        of: page, to: Int.random(in: 1...pages.count, using: &random))
                    continue
                }
                let place = (page - 1) * pages.size
                    + Int.random(in: 0..<pages.size - 40, using: &random)
                for offset in 0..<Int.random(in: 1...40, using: &random) {
                    pages.bytes[place + offset] = .random(in: 0...255, using: &random)
                }
            }
            let damaged = try directory("damaged-\(seed)", of: pages)
            let store: LogStore, count: Int, losses: LogLosses
            do {
                (store, count, losses) = try await taken(from: damaged, "new-\(seed)")
            } catch is GraphStoreError {
                unreadable += 1
                continue
            }
            let ids = Set(
                try await store.column("SELECT id FROM change WHERE state <> 0").map { $0.blob! })
            #expect(ids.count == count, "seed \(seed)")
            #expect(ids.isSubset(of: original.ids), "seed \(seed)")
            let isSaid = losses.count >= original.ids.count - count || losses.mayBeMore
            #expect(isSaid, "seed \(seed)")
            if await isRefusedForLosses(damaged) { #expect(!losses.isEmpty, "seed \(seed)") }
            if losses.isEmpty {
                #expect(try await store.state() == original.state, "seed \(seed)")
                whole += 1
            }
        }
        print("random damage: \(whole) whole, \(unreadable) unreadable, of \(runs)")
        #expect(whole > runs / 4 && whole < runs && unreadable < runs / 4)
    }

    /// The ids of the changes that come out of the file, and what is said to be lost.
    private func read(
        _ pages: DatabasePages
    ) throws -> (ids: Set<Data>, lost: Set<Int64>, losses: LogLosses, scanned: Set<Data>) {
        let directory = try directory(UUID().uuidString, of: pages)
        defer { try? FileManager.default.removeItem(at: directory) }
        let log = try DamagedLog(of: directory, itemCap: Self.itemCap)
        var ids = Set<Data>()
        func take(_ change: DamagedLog.Change) -> Bool { ids.insert(change.id.bytes).inserted }
        while case let changes = try log.nextChanges(), !changes.isEmpty {
            for change in changes { log.note(change, isNew: take(change)) }
        }
        _ = try log.takeNamedChanges({ _ in false }, take)
        _ = try log.previous()
        let losses = try log.losses { ids.contains($0.bytes) }

        // What SQLite alone reads of the table, from both ends
        var scanned = Set<Data>()
        let db = try SQLiteConnection(
            path: directory.appending(path: "graph.sqlite3").path, create: false,
            isReadOnly: true)
        for order in ["ASC", "DESC"] {
            try? db.forEach("SELECT bytes FROM change NOT INDEXED ORDER BY n \(order)") {
                let id = $0[0].blob.flatMap { LogOperation.decode($0).verdict.id }
                if let id { scanned.insert(id.bytes) }
            }
        }
        return (ids, Set(losses.changes.map(\.number)), losses, scanned)
    }

    /// A search by a number goes wrong at such a key, though all rows are there.
    @Test func damagedKeysOfInnerPages() async throws {
        let original = try await original(isLarge: true)
        let table = original.pages.tree(from: original.roots[Self.table]!)
        for page in table where original.pages.isInner(page) {
            let start = (page - 1) * original.pages.size
            let count = original.pages.number(at: start + 3, length: 2)
            for cell in Set([0, count / 2, count - 1]) {
                for bit in [0x01, 0x20, 0x60] as [UInt8] {
                    var pages = original.pages
                    let place = pages.number(at: start + 12 + 2 * cell, length: 2)
                    // After the number of the page below
                    pages.bytes[start + place + 4] ^= bit
                    let found = try read(pages)
                    #expect(found.ids == original.ids && found.losses.isEmpty)
                }
            }
        }
    }

    /// The bytes and the index still tell which change it is, and nothing is missing up to the
    /// wrong number.
    @Test(arguments: [0x01, 0x20, 0x40] as [UInt8])
    func damagedNumberOfARow(bit: UInt8) async throws {
        var original = try await original()
        let page = original.leaves(Self.table)[100]
        let row = original.rows(on: page).max { $0.key < $1.key }!
        let place = original.pages.bytes[row.value...].firstIndex { $0 < 128 }! + 1
        original.pages.bytes[place] ^= bit
        let found = try read(original.pages)
        #expect(found.ids == original.ids && found.losses.isEmpty)
    }

    @Test func damagedNumberOfARowWithoutAnID() async throws {
        var original = try await original()
        let page = original.leaves(Self.table)[100]
        let (number, row) = original.rows(on: page).max { $0.key < $1.key }!
        let start = original.pages.bytes[row...].firstIndex { $0 < 128 }! + 1
        original.pages.bytes[start] ^= 0x04
        // The type of the id, after the length of the header and the type of the number
        let types = original.pages.bytes[start...].firstIndex { $0 < 128 }! + 2
        original.pages.bytes[types + 1] = 0
        let found = try read(original.pages)
        #expect(original.ids.subtracting(found.ids) == [original.idOf[number]!])
        #expect(found.lost == [number] && found.losses.count == 1 && !found.losses.mayBeMore)
    }

    @Test func damagedNumberInTheIndex() async throws {
        var original = try await original()
        // After the id of 16 bytes
        let place = original.idInIndex(of: 200) + 16
        original.pages.bytes[place] ^= 0x40
        let found = try read(original.pages)
        #expect(found.ids == original.ids && found.losses.isEmpty)

        // If the change is lost too, its row says its number, and not a number below 0.
        original.pages.bytes[place] ^= 0xC0
        original.pages.set([66], at: original.id(of: 200) + 500)
        #expect(try read(original.pages).lost == [200])
    }

    /// An index with a damaged id is out of order, so a search in it can miss any other id, or end
    /// at the damaged one. The ids are the same at each run, and some of these searches do.
    @Test func damagedOrderOfTheIndex() async throws {
        let store = try scratch.store("g", itemCap: Self.itemCap)
        let named = ChangeID(uncheckedBytes: Data(repeating: 0x80, count: 16))
        try await store.receive(try (1...40).map { n in
            // Those after a large one are read after what is before it was stored.
            let actions: [LogAction] = n == 20
                ? (0..<1_100).map {
                    .setData(node($0), .inline(Data(repeating: 65, count: 1_000)), replaces: [])
                }
                : [.addNode(node(n), created: nil)]
            return try LogOperation(
                device: otherDevice, previous: n == 30 ? named : nil,
                timestamp: HLC(wall: 1_760_000_000_000, counter: 0),
                random: ChangeRandom(uncheckedBytes: Data(repeating: UInt8(n), count: 8)),
                program: "test 2", zone: 0, actions: actions
            ).encoded()
        })
        var original = try await Self.original(of: store, large: 20)
        let newest = original.idOf.keys.max()!
        let placeholder = try await store.column("SELECT n FROM change WHERE state = 0")[0].int64!
        original.idOf[placeholder] = named.bytes

        for number in original.idOf.keys.sorted() {
            for byte in [0x00, 0xFF] as [UInt8] {
                var pages = original.pages
                let place = original.idInIndex(of: number)
                pages.set([UInt8](repeating: byte, count: 16), at: place)
                var found = try read(pages)
                #expect(found.ids == original.ids && found.losses.isEmpty, "\(number), \(byte)")
                if number == newest { continue }
                // Only the index still says which change these bytes are.
                pages.set(Self.otherID, at: original.id(of: newest))
                found = try read(pages)
                #expect(found.ids == original.ids && found.losses.isEmpty, "\(number), \(byte)")
            }
        }
        // One that is only named was never there.
        original.pages.bytes[original.idInIndex(of: placeholder) + 16] ^= 0x01
        #expect(try read(original.pages).losses.isEmpty)
    }

    /// Such a number can itself be the damage, so it makes no list.
    @Test(arguments: [
        ("UPDATE data SET change = 900 WHERE change = 50", true),
        // The bytes of the change say which one it really names.
        ("UPDATE change SET previous = 900 WHERE n = 50", false),
        ("UPDATE meta SET value = 900 WHERE key = 'previous'", true),
        ("UPDATE meta SET value = 'x' WHERE key = 'previous'", true),
        ("INSERT INTO segment_change VALUES (1, 900)", true),
    ]) func numbersOfOtherTables(sql: String, mayBeMore: Bool) async throws {
        let original = try await original(then: sql)
        let found = try read(original.pages)
        #expect(found.ids == original.ids && found.losses.count == 0)
        #expect(found.losses.mayBeMore == mayBeMore)
    }

    /// Whether a rebuild in place refuses since the log lacks changes. If not, it is made.
    private func isRefusedForLosses(_ directory: URL) async -> Bool {
        do {
            var options = scratch.options
            options.itemCap = Self.itemCap
            _ = try await LogStore(at: directory, options: options).rebuildFromLog()
            return false
        } catch { return "\(error)".hasSuffix("(log-incomplete)") }
    }

    /// What makes a rebuild refuse for a loss never goes without a word here.
    @Test(arguments: [false, true]) func saysALossWhereARebuildRefuses(isOlder: Bool) async throws {
        let damages = (1...8).map { "DELETE FROM change WHERE n = \($0)" } + [
            "DELETE FROM change WHERE n IN (7, 8); UPDATE sqlite_sequence SET seq = 2",
            "DELETE FROM change WHERE n IN (7, 8); DELETE FROM sqlite_sequence",
            "DELETE FROM change WHERE n = 8; INSERT INTO meta VALUES ('given_up', 1)",
            "DELETE FROM change",
            "UPDATE meta SET value = 99 WHERE key = 'previous'",
            "UPDATE meta SET value = 'x' WHERE key = 'previous'",
            "UPDATE edge SET change = 99", "UPDATE node SET change = 99 WHERE change = 1",
            "UPDATE data SET change = 99", "UPDATE change SET previous = 99 WHERE n = 3",
            "INSERT INTO segment_change VALUES (1, 99)",
            // Then it seems to be one that others only name.
            """
            UPDATE change SET state = 0, not_sent = 0, previous = NULL, device = NULL, hlc_wall = NULL,
              hlc_counter = NULL, length = NULL, bytes = NULL WHERE n = 7
            """,
        ]
        var refused = 0
        for (number, damage) in damages.enumerated() {
            let store = try scratch.store("g\(number)", itemCap: Self.itemCap)
            for n in 1...6 { try await store.write { try $0.addNode(node(n)) } }
            try await store.write {
                try $0.insertEdge(edge(1, 2, 3))
                try $0.setData(.inline(Data([1])), of: node(4))
            }
            try await store.receive([try operation([.addNode(node(9), created: nil)])])
            if isOlder { try await store.run(LostChangesTests.older) }
            for sql in damage.split(separator: ";")
            where !(isOlder && sql.contains("sqlite_sequence")) { try await store.run(String(sql)) }
            let losses = try await taken(from: store.directory, "new\(number)").losses
            if await isRefusedForLosses(store.directory) {
                #expect(!losses.isEmpty, "\(damage)")
                refused += 1
            }
        }
        #expect(refused > 12)
    }

    /// Nothing names them, and the numbers say how many there were.
    @Test(arguments: [
        ("DELETE FROM change WHERE n = 100", 1, 1),
        ("DELETE FROM change WHERE n = (SELECT value FROM meta WHERE key = 'previous')", 1, 1),
        // A rebuild leaves nothing that names one that it gave up.
        (
            """
            DELETE FROM change WHERE n IN (100, 101); INSERT INTO meta VALUES ('given_up', 1);
            DELETE FROM edge WHERE change = 100; DELETE FROM data WHERE change = 100;
            DELETE FROM node WHERE change = 100
            """, 2, 1
        ),
    ]) func rowsThatAreGone(sql: String, gone: Int, isNew: Int) async throws {
        let original = try await original(then: sql)
        let found = try read(original.pages)
        #expect(found.ids.count == original.ids.count - gone)
        #expect(found.losses == { var losses = LogLosses(); losses.unnamed = isNew; return losses }())
    }

    /// The number of a row that can't be read may be damaged too, so it doesn't count as the highest.
    @Test func numberOfALostRow() async throws {
        let original = try await original(
            then: "UPDATE change SET n = 20000, bytes = zeroblob(length) WHERE n = 50")
        let found = try read(original.pages)
        #expect(found.ids.count == original.ids.count - 1)
        #expect(found.losses.count == 1 && found.losses.mayBeMore)
    }

    /// Without the highest number, the newest changes can be gone without a trace.
    @Test(arguments: [
        "DELETE FROM sqlite_sequence", "UPDATE sqlite_sequence SET seq = 'x'",
        // More than the file has room for
        "UPDATE sqlite_sequence SET seq = 1 << 40",
        // Fewer than there are
        "UPDATE sqlite_sequence SET seq = 2",
        // More than there are numbers without a change
        "INSERT INTO meta VALUES ('given_up', 9)",
    ]) func noHighestNumber(sql: String) async throws {
        let original = try await original(then: sql)
        let found = try read(original.pages)
        #expect(found.ids == original.ids && found.lost.isEmpty)
        #expect(found.losses.unnamed == 0 && found.losses.mayBeMore)
    }

    /// Older programs didn't record the highest number.
    @Test(arguments: [(0, [], false), (2, [2], false), (3, [], true)] as [(Int, [Int64], Bool)])
    func olderGraph(gone: Int, lost: [Int64], mayBeMore: Bool) async throws {
        let store = try scratch.store("g")
        for n in 1...3 { try await store.write { try $0.addNode(node(n)) } }
        try await store.run("\(LostChangesTests.older); DELETE FROM change WHERE n = \(gone)")
        let losses = try await taken(from: store.directory, "new").losses
        #expect(losses.changes.map(\.number) == lost)
        #expect(losses.unnamed == 0 && losses.mayBeMore == mayBeMore)
    }

    /// Nothing says whether such a gap is a new loss or one that a rebuild gave up.
    @Test func gapOfAnOlderGraph() async throws {
        let store = try scratch.store("g")
        for n in 1...4 { try await store.write { try $0.addNode(node(n)) } }
        try await store.run("""
            \(LostChangesTests.older); DELETE FROM change WHERE n = 2;
            INSERT INTO meta VALUES ('maintenance', 'rebuilding')
            """)
        #expect(try await store.rebuildFromLog())
        let losses = try await taken(from: store.directory, "new").losses
        #expect(losses.count == 0 && losses.mayBeMore)
    }

    /// What a rebuild gave up isn't lost once more.
    @Test func numbersThatWereGivenUp() async throws {
        let store = try scratch.store("g")
        for n in 1...4 { try await store.write { try $0.addNode(node(n)) } }
        // The next one names the first, which is gone, and nothing names the last.
        try await store.run("""
            DELETE FROM change WHERE n IN (1, 4); INSERT INTO meta VALUES ('maintenance', 'rebuilding')
            """)
        #expect(try await store.rebuildFromLog())
        #expect(try await taken(from: store.directory, "new").losses.isEmpty)
        try await store.write { try $0.addNode(node(5)) }
        try await store.run("DELETE FROM change WHERE n = 5")
        #expect(try await taken(from: store.directory, "next").losses.unnamed == 1)
    }

    /// Whatever type SQLite reads for a value, also a real number that is no whole one.
    @Test func typesOfTheValuesOfARow() async throws {
        let original = try await original()
        let page = original.leaves(Self.table)[60]
        let (number, row) = original.rows(on: page).max { $0.key < $1.key }!
        // After the length of the row, its number, and the length of the header
        var types = row
        for _ in 0..<2 { types = original.pages.bytes[types...].firstIndex { $0 < 128 }! + 1 }
        types += 1
        for column in 1..<10 {
            for type in 0..<10 as Range<UInt8> {
                var pages = original.pages
                pages.bytes[types + column] = type
                let found = try read(pages)
                let gone = original.ids.subtracting(found.ids)
                #expect(gone.isSubset(of: [original.idOf[number]!]))
                #expect(found.lost == (gone.isEmpty ? [] : [number]))
            }
        }
    }

    /// One to three bytes anywhere, most of them in the log. Set `DAMAGE_SEEDS` for more.
    @Test func smallDamage() async throws {
        let original = try await original()
        let table = original.pages.tree(from: original.roots[Self.table]!)
            + original.pages.tree(from: original.roots[Self.index]!)
        let seeds = ProcessInfo.processInfo.environment["DAMAGE_SEEDS"].flatMap(UInt64.init) ?? 100
        var (unreadable, lossy) = (0, 0)
        for seed in 0..<seeds {
            var random = SeededRandom(state: seed)
            var pages = original.pages
            let page = Int.random(in: 0..<3, using: &random) > 0
                ? table.randomElement(using: &random)!
                : Int.random(in: 1...pages.count, using: &random)
            let start = (page - 1) * pages.size
            // Where the rows begin and what is before them decides how all else is read.
            let place = Bool.random(using: &random)
                ? Int.random(in: 0..<200, using: &random)
                : Int.random(in: 0..<pages.size - 4, using: &random)
            for offset in 0..<Int.random(in: 1...3, using: &random) {
                pages.bytes[start + place + offset] = .random(in: 0...255, using: &random)
            }
            let found: (ids: Set<Data>, lost: Set<Int64>, losses: LogLosses, scanned: Set<Data>)
            do {
                found = try read(pages)
            } catch let error as GraphStoreError {
                #expect(page == 1, "seed \(seed): \(error)")
                unreadable += 1
                continue
            }
            let missed = found.scanned.intersection(original.ids).subtracting(found.ids)
            #expect(missed.isEmpty, "seed \(seed)")
            #expect(found.ids.isSubset(of: original.ids), "seed \(seed)")
            let gone = original.idOf.filter { !found.ids.contains($0.value) }
            let isSaid = found.losses.count >= gone.count || found.losses.mayBeMore
            #expect(isSaid, "seed \(seed): \(gone.keys.sorted())")
            // The only one that isn't one of them is a change that is only named.
            let wrong = found.lost.subtracting(gone.keys)
            #expect(wrong.count <= 1, "seed \(seed): \(wrong.count)")
            if page != original.roots["sqlite_sequence"] {
                #expect(found.losses.count <= gone.count + 1, "seed \(seed): \(found.losses)")
            }
            if !gone.isEmpty { lossy += 1 }
        }
        print("small damage: \(lossy) with losses, \(unreadable) unreadable, of \(seeds)")
        #expect(lossy > seeds / 20 && unreadable < seeds / 5)
    }

    /// What the bucket has comes back from there, so whoever lost a change wants to know it.
    @Test func whatWasUploaded() async throws {
        var original = try await original(
            then: """
                UPDATE meta SET value = 'synced' WHERE key = 'mode';
                UPDATE change SET not_sent = 0 WHERE n <= 100
                """)
        let pages = [20, 120].map { original.leaves(Self.table)[$0] }
        let lost = pages.map(original.numbers)
        for page in pages { original.pages.zero(page) }
        let found = try await taken(from: directory("damaged", of: original.pages), "new").losses.changes
        // The mark is lost with the row.
        #expect(Set(found.filter { $0.isUploaded == nil }.map(\.number)) == lost[0])
        #expect(Set(found.filter { $0.isUploaded == false }.map(\.number)) == lost[1])

        original.pages.zero(original.roots["change_not_sent"]!)
        let unsure = try await taken(from: directory("unsure", of: original.pages), "other").losses.changes
        #expect(unsure.count == found.count && unsure.allSatisfy { $0.isUploaded == nil })
    }

    /// Only the mark in the row says that a change was uploaded, and only while nothing else says
    /// that it may not be so.
    @Test(arguments: [
        ("UPDATE change SET not_sent = 0", true),
        ("UPDATE change SET not_sent = 7", false),
        ("SELECT 1", false),
        ("UPDATE change SET not_sent = 0; INSERT INTO sync_state VALUES ('repair', 2)", nil),
        ("""
            UPDATE change SET not_sent = 0;
            INSERT INTO sync_state VALUES ('missing_changes', '[[1,2]]')
            """, nil),
        ("UPDATE change SET not_sent = 0; DROP TABLE sync_state", nil),
    ] as [(String, Bool?)]) func whetherADamagedChangeWasUploaded(sql: String, isUploaded: Bool?)
        async throws
    {
        let store = try scratch.store("g")
        for n in 1...3 { try await store.write { try $0.addNode(node(n)) } }
        try await store.run("UPDATE meta SET value = 'synced' WHERE key = 'mode'; \(sql)")
        try await store.run("UPDATE change SET bytes = zeroblob(9) WHERE n = 2")
        let lost = try await taken(from: store.directory, "new").losses.changes
        #expect(lost.map(\.number) == [2] && lost[0].isUploaded == isUploaded)
    }

    /// Of a lost change, only the tables can still say how much it did, as far as they can be read.
    @Test func whatLostChangesAdded() async throws {
        let store = try scratch.store("g")
        try await store.write { for n in 1...3 { try $0.addNode(node(n)) } }
        try await store.write { try $0.setData(.inline(Data("a".utf8)), of: node(1)) }
        try await store.write { _ = try $0.deleteNode(node(3)) }
        try await store.run(
            """
            INSERT INTO edge VALUES (2, 9, 'a', 'b', 'c');
            UPDATE change SET bytes = zeroblob(9)
            """)
        func added(_ name: String) async throws -> [LostChange.Added?] {
            try await taken(from: store.directory, name).losses.changes.map(\.added)
        }
        #expect(try await added("new")
            == [.init(nodes: 2), .init(edges: 1, versionsOfData: 1), nil])
        try await store.run("DROP TABLE data")
        #expect(try await added("other") == [.init(nodes: 2), .init(edges: 1), nil])
    }

    /// SQLite's lock is one of the process, and closing the file in any other way drops it. Then
    /// another program could take the WAL away that is being read.
    @Test func keepsItsLock() async throws {
        let file = try directory("g", of: try await original().pages)
            .appending(path: "graph.sqlite3").path as String
        let log = try DamagedLog(
            of: URL(filePath: file).deletingLastPathComponent(), itemCap: Self.itemCap)
        await #expect(processExitsWith: .success) { [file = file as String] in
            // The bytes that whoever reads has locked (SHARED_FIRST and SHARED_SIZE)
            var lock = flock(
                l_start: 0x4000_0002, l_len: 510, l_pid: 0, l_type: Int16(F_WRLCK),
                l_whence: Int16(SEEK_SET))
            let result = fcntl(open(file, O_RDWR), F_GETLK, &lock)
            exit(result == 0 && lock.l_type == F_RDLCK ? 0 : 1)
        }
        withExtendedLifetime(log) {}
    }

    /// The changes that are still in the WAL count, and stay there.
    @Test func whatIsInTheWAL() async throws {
        let store = try scratch.store("g")
        for n in 1...30 { try await store.write { try $0.addNode(node(n)) } }
        let copy = scratch.root.appending(path: "copy")
        try FileManager.default.copyItem(at: store.directory, to: copy)
        try FileManager.default.removeItem(at: copy.appending(path: "graph.sqlite3-shm"))
        #expect(try Data(contentsOf: copy.appending(path: "graph.sqlite3-wal")).count > 30 * 4_096)
        let (new, count, lost) = try await taken(from: copy, "new")
        #expect(count == 30 && lost.isEmpty)
        #expect(try await new.state() == store.state())
    }

    /// The next change of the new graph names the last one of the old, so that others notice if
    /// that is lost.
    @Test func goesOnAfterTheLastChange() async throws {
        let old = try scratch.store("g")
        for n in 1...3 { try await old.write { try $0.addNode(node(n)) } }
        let new = try await taken(from: old.directory, "new").store
        try await new.write { try $0.addNode(node(4)) }
        let last = try #require(try await old.ownChanges().last)
        let next = try #require(try await new.ownChanges().last)
        guard case .valid(_, let header) = LogOperation.decode(next).verdict else {
            Issue.record("it isn't valid")
            return
        }
        #expect(header.previous == id(last))
        #expect(try await new.deviceID() != old.deviceID())
    }

    /// However long the log is, only about as much as a transaction holds is in memory.
    @Test func readsInParts() async throws {
        let store = try scratch.store("g", itemCap: Self.itemCap)
        for n in 0..<30 {
            try await store.write { change in
                for m in 0..<100 {
                    try change.setData(
                        .inline(Data(repeating: UInt8(n), count: 1_000)), of: node(m))
                }
            }
        }
        let log = try DamagedLog(of: store.directory, itemCap: Self.itemCap)
        #expect(try log.largestChange() > 100_000)
        var batches: [Int] = []
        while case let changes = try log.nextChanges(), !changes.isEmpty {
            batches.append(changes.map(\.bytes.count).reduce(0, +))
        }
        #expect(batches.count > 2)
        #expect(batches.allSatisfy { $0 < LogStore.batchSize + 120_000 })
    }
}
