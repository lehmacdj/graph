import CSQLite
import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore
import GraphSync

/// An edit as its device wrote it
struct Edit {
    var device: String, bytes: String
    var added: Set<Int>, removed: Set<Int>
    /// Whether its device was undamaged then, so that it removed what the user saw
    var isFromWhole: Bool
}

/// Damage of a device's database, by a disk or by another program. A change that the log still
/// holds must reach the other devices, or its device must say something, and nothing wrong may
/// reach them.
extension World {
    static let besideDamage: Set = [
        "damage", "requests", "outages", "crash", "between", "copy", "restore", "gone", "repair",
        "merge", "same", "move", "edges", "pause", "parallel", "stopped", "joining", "many",
        "retire", "loss", "status", "ends", "files", "first", "rebuild", "lost",
        "trace",
    ]

    // MARK: What was edited

    /// Makes an edit and keeps its change.
    func record(_ d: Device) async throws {
        let before = isPresent(d) ? newest(d) : nil
        let had = added
        lastRemoved = []
        try await makeEdit(d)
        let new = added.subtracting(had)
        guard !new.isEmpty || !lastRemoved.isEmpty else { return }
        let changes = select(
            d, "SELECT hex(id), hex(bytes) FROM change NOT INDEXED WHERE n > \(before ?? 0)")
        guard changes.count == 1, before != nil || d.damage.isEmpty else {
            count("edits whose change can't be found")
            // Its device may have written it all the same, and sent it.
            mayBeLost.formUnion(new.union(lastRemoved))
            return
        }
        made[changes[0][0]] = Edit(
            device: d.name, bytes: changes[0][1], added: new, removed: lastRemoved,
            isFromWhole: d.damage.isEmpty)
        if !d.damage.isEmpty { d.owes.insert(changes[0][0]) }
    }

    private func newest(_ d: Device) -> Int64? {
        select(d, "SELECT coalesce(max(n), 0) FROM change NOT INDEXED").first
            .flatMap { Int64($0[0]) }
    }

    /// The edits whose changes are in the log as they were written, read without an index. A row
    /// without a length only stands for a change that another names.
    func held(_ d: Device) -> Set<String> {
        var held: Set<String> = []
        // From both ends, in case that something in between can't be read
        for order in ["", " ORDER BY n DESC"] {
            for row in select(d, "SELECT hex(id), hex(bytes) FROM change NOT INDEXED"
                + " WHERE length IS NOT NULL" + order) {
                if let edit = made[row[0]], edit.bytes == row[1] { held.insert(row[0]) }
            }
        }
        return held
    }

    /// Data that nobody wrote can only be damage.
    func fact(of hash: ContentHash, _ d: Device) -> Int? {
        if let fact = versions[hash] { return fact }
        early.append("\(d.name) shows data that nobody wrote")
        return nil
    }

    /// The rows up to the first that can't be read
    func select(_ d: Device, _ sql: String) -> [[String]] {
        var db: OpaquePointer?, query: OpaquePointer?, rows: [[String]] = []
        defer {
            sqlite3_finalize(query)
            sqlite3_close(db)
        }
        guard sqlite3_open_v2(databasePath(d), &db, SQLITE_OPEN_READWRITE, nil) == SQLITE_OK,
            sqlite3_prepare_v2(db, sql, -1, &query, nil) == SQLITE_OK
        else { return [] }
        while sqlite3_step(query) == SQLITE_ROW {
            rows.append((0..<sqlite3_column_count(query)).map {
                sqlite3_column_text(query, $0).map { String(cString: $0) } ?? ""
            })
        }
        return rows
    }

    // MARK: Errors

    /// A device whose database is damaged may fail at anything. That is said.
    func tolerate(_ d: Device?, _ body: () async throws -> Void) async throws {
        do { try await body() } catch {
            guard let d = d ?? stepping, !d.damage.isEmpty else { throw error }
            let text = "\(error)".replacing(#/[0-9a-f]{12,}/#, with: "…").prefix(110)
            note("\(d.name) fails: \(error)")
            thrown[d.name] = String(text)
            (isOut, crashIn, stopIn, wasStopped) = (false, nil, nil, false)
            close(d)
        }
    }

    // MARK: Damage

    /// Returns whether the program was killed for it.
    func damageBetween(_ d: Device) async throws -> Bool {
        guard isPresent(d) else { return false }
        if random.chance(0.15) {
            checkpoint(d)
            d.olderFile = try Data(contentsOf: URL(filePath: databasePath(d)))
        }
        guard random.chance(0.06) else { return false }
        if World.only == nil, random.chance(0.2) { return try damageWAL(d) }
        try damage(d)
        if random.chance(0.5) { close(d) }
        return false
    }

    func checkpoint(_ d: Device) {
        if let db = try? connection(d) {
            sqlite3_exec(db, "PRAGMA wal_checkpoint(TRUNCATE)", nil, nil, nil)
            sqlite3_close(db)
        }
    }

    func isDamaged(_ d: Device, _ what: String) {
        damages += 1
        d.damage.append(what)
        d.owes = held(d)
        note("DAMAGE of \(d.name): \(what)")
        count("damage: \(what)")
    }

    func damage(_ d: Device) throws {
        guard damages < 2, isPresent(d) else { return }
        if World.only != nil { return try random.chance(0.5) ? damageRow(d) : damageIndex(d) }
        switch Double.random(in: 0..<1, using: &random) {
        case ..<0.45: try damageRow(d)
        case ..<0.65: try damageIndex(d)
        case ..<0.92: try damagePage(d)
        default: try damageFile(d)
        }
    }

    /// With DAMAGE in the environment, only rows and indexes are damaged whose name begins so.
    private static let only = ProcessInfo.processInfo.environment["DAMAGE"]
    private func isWanted(_ what: String) -> Bool { what.hasPrefix(wanted ?? World.only ?? "") }

    /// The key of a random row
    private func pick(_ d: Device, _ key: String, _ from: String) -> String? {
        select(d, "SELECT \(key) FROM \(from) ORDER BY 1").randomElement(using: &random)?[0]
    }

    func change(_ d: Device, _ sql: String) throws {
        let db = try connection(d)
        defer { sqlite3_close(db) }
        try run("PRAGMA writable_schema = ON; " + sql, on: db)
    }

    private static let facts = ["edge", "node", "data"]

    func damageRow(_ d: Device) throws {
        let table = World.facts.randomElement(using: &random)!
        let column = table == "edge" ? "o" : "n"
        let otherByte = """
            UPDATE change
            SET bytes = CAST(substr(bytes, 1, 8) || x'ff' || substr(bytes, 10) AS BLOB)
            WHERE n = K
            """
        // What is damaged, one of which rows, and how. K is the key of the row.
        let kinds: [(String, String, String, String)] = [
            ("the bytes of a change", "n", "change WHERE length(bytes) > 9",
             otherByte),
            ("the bytes of an unsent change", "n", "change WHERE not_sent = 1", otherByte),
            ("not_sent from 1 to 0", "n", "change WHERE not_sent = 1",
             "UPDATE change SET not_sent = 0 WHERE n = K"),
            ("the last not_sent from 1 to 0", "n",
             "change WHERE not_sent = 1 AND n = (SELECT max(n) FROM change)",
             "UPDATE change SET not_sent = 0 WHERE n = K"),
            ("not_sent from 0 to 1", "n", "change WHERE not_sent = 0 AND state <> 0",
             "UPDATE change SET not_sent = 1 WHERE n = K"),
            ("not_sent from 1 to 2", "n", "change WHERE not_sent = 1",
             "UPDATE change SET not_sent = 2 WHERE n = K"),
            ("change_not_sent that is gone", "n", "change WHERE not_sent = 1",
             "DROP INDEX IF EXISTS change_not_sent"),
            ("change_not_sent of another column", "n", "change WHERE not_sent = 1",
             """
             DROP INDEX IF EXISTS change_not_sent;
             CREATE INDEX change_not_sent ON change (state)
             """),
            ("a state from applied to pending", "n", "change WHERE state = 3",
             "UPDATE change SET state = 1 WHERE n = K"),
            ("a state from applied to waiting", "n", "change WHERE state = 3",
             "UPDATE change SET state = 2 WHERE n = K"),
            ("a state from applied to named", "n", "change WHERE state = 3",
             "UPDATE change SET state = 0 WHERE n = K"),
            ("a state from applied to invalid", "n", "change WHERE state = 3",
             "UPDATE change SET state = 4 WHERE n = K"),
            ("the id of a change", "n", "change",
             "UPDATE change SET id = CAST(x'ff' || substr(id, 2) AS BLOB) WHERE n = K"),
            ("the device of a change", "n", "change WHERE device IS NOT NULL",
             "UPDATE change SET device = CAST(x'ff' || substr(device, 2) AS BLOB) WHERE n = K"),
            ("a change that is gone", "n", "change", "DELETE FROM change WHERE n = K"),
            ("a row of \(table) that is gone", "change || ' AND idx = ' || idx", table,
             "DELETE FROM \(table) WHERE change = K"),
            ("the id in a row of \(table)", "change || ' AND idx = ' || idx", table,
             "UPDATE \(table) SET \(column) = 'f' || substr(\(column), 2) WHERE change = K"),
            ("the change in a row of \(table)", "change || ' AND idx = ' || idx", table,
             "UPDATE OR IGNORE \(table) SET change = change + 1 WHERE change = K"),
            ("read_to, too far", "'x' || quote(device)", "device",
             "UPDATE device SET read_to = read_to + 3 WHERE 'x' || quote(device) = 'K'"),
            ("read_to, not far enough", "'x' || quote(device)", "device WHERE read_to > 0",
             "UPDATE device SET read_to = 0 WHERE 'x' || quote(device) = 'K'"),
            ("a segment that is gone", "n", "segment", "DELETE FROM segment WHERE n = K"),
            ("the changes of a segment", "segment", "segment_change",
             "DELETE FROM segment_change WHERE segment = K"),
            ("the previous change", "key", "meta WHERE key = 'previous'",
             "DELETE FROM meta WHERE key = 'K'"),
        ]
        guard let (what, key, from, sql) = kinds.filter({ isWanted($0.0) })
            .randomElement(using: &random) else { return }
        guard let row = pick(d, key, from) else { return }
        try change(d, sql.replacingOccurrences(
            of: "K", with: row.replacingOccurrences(of: "'", with: "''")))
        isDamaged(d, what)
    }

    /// A row that changes while one of its table's indexes doesn't
    func damageIndex(_ d: Device) throws {
        let key = "change || ' AND idx = ' || idx"
        let kinds: [(String, String, String, String)] = [
            ("change_not_sent", "n", "change WHERE not_sent = 1",
             "UPDATE change SET not_sent = 0 WHERE n = K"),
            ("change_open", "n", "change WHERE state = 3",
             "UPDATE change SET state = 1 WHERE n = K"),
            ("node_n", key, "node", "DELETE FROM node WHERE change = K"),
            ("data_n", key, "data", "DELETE FROM data WHERE change = K"),
            ("edge_slo", key, "edge", "DELETE FROM edge WHERE change = K"),
        ]
        guard let (index, key, from, sql) = kinds.filter({ isWanted($0.0) })
            .randomElement(using: &random) else { return }
        // Either the index lacks what the table has, or it has what the table lacks.
        let lacks = index == "change_not_sent" && random.chance(0.8)
        guard let row = pick(d, key, from),
            let entry = select(
                d, "SELECT rootpage, sql FROM sqlite_schema WHERE name = '\(index)'").first
        else { return }
        let sql1 = sql.replacingOccurrences(of: "K", with: row)
        // The entry of the index goes with the row, and only the row comes back.
        if lacks { try change(d, sql1) }
        try change(d, "DELETE FROM sqlite_schema WHERE name = '\(index)'")
        try change(d, lacks ? "UPDATE change SET not_sent = 1 WHERE n = \(row)" : sql1)
        let table = from.prefix { $0 != " " }
        try change(
            d, "INSERT INTO sqlite_schema VALUES ('index', '\(index)', '\(table)', \(entry[0]), "
                + "'\(entry[1])')")
        isDamaged(d, "\(index) \(lacks ? "lacks a row" : "has a row too many")")
    }

    private func damagePage(_ d: Device) throws {
        checkpoint(d)
        let url = URL(filePath: databasePath(d))
        let now = try Data(contentsOf: url), size = 4096
        guard now.count >= 2 * size else { return }
        let page = Int.random(in: 0..<now.count / size, using: &random)
        let range = page * size..<(page + 1) * size
        let root = select(
            d, "SELECT name FROM sqlite_schema WHERE rootpage = \(page + 1)").first?[0]
        let of = page == 0 ? "the schema" : root ?? "something larger"
        var bytes = Data(now[range]), what = ""
        switch Double.random(in: 0..<1, using: &random) {
        case ..<0.5:
            guard let older = d.olderFile, older.count >= range.upperBound,
                older[range] != now[range]
            else { return }
            (bytes, what) = (Data(older[range]), "an older page")
        case ..<0.75:
            let at = Int.random(in: 0..<size, using: &random)
            guard bytes[at] != 0 else { return }
            bytes[at] ^= 1 << Int.random(in: 0..<8, using: &random)
            what = "a bit in a page"
        default: (bytes, what) = (Data(count: size), "an empty page")
        }
        let file = try FileHandle(forWritingTo: url)
        try file.seek(toOffset: UInt64(range.lowerBound))
        try file.write(contentsOf: bytes)
        try file.close()
        isDamaged(d, "\(what) of \(of)")
    }

    private func damageFile(_ d: Device) throws {
        let files = select(
            d,
            """
            SELECT lower(hex(d.hash)) FROM data d JOIN change c ON c.n = d.change
            WHERE d.inline IS NULL AND d.hash IS NOT NULL AND c.not_sent = 1 ORDER BY 1
            """)
        guard let hash = files.randomElement(using: &random)?[0] else { return }
        let file = d.directory.appending(path: "blobs/\(hash.prefix(2))/\(hash)")
        guard FileManager.default.fileExists(atPath: file.path) else { return }
        let isGone = random.chance(0.5)
        try FileManager.default.removeItem(at: file)
        if !isGone { try Data(count: 2_000).write(to: file) }
        isDamaged(d, isGone ? "a file that is gone" : "a file with other bytes")
    }

    /// The program is killed, and the end of the WAL doesn't come back.
    private func damageWAL(_ d: Device) throws -> Bool {
        let wal = databasePath(d) + "-wal"
        guard damages < 2, let bytes = FileManager.default.contents(atPath: wal), bytes.count > 100
        else { return false }
        let to = root.appending(path: "after-damage-\(UUID())")
        try copyGraph(d.directory, to: to)
        (d.engine, d.store, d.directory) = (nil, nil, to)
        let copy = URL(filePath: databasePath(d) + "-wal")
        try? FileManager.default.removeItem(atPath: databasePath(d) + "-shm")
        let at = Int.random(in: 0..<bytes.count, using: &random)
        var what = "the end of the WAL"
        switch Double.random(in: 0..<1, using: &random) {
        case ..<0.4: try bytes.prefix(at).write(to: copy)
        case ..<0.8:
            var changed = bytes
            changed[at] ^= 1
            try changed.write(to: copy)
            what = "a bit of the WAL"
        default:
            try FileManager.default.removeItem(at: copy)
            what = "the whole WAL"
        }
        isDamaged(d, what)
        return true
    }

    // MARK: The end

    func endWithDamage() async throws -> [String] {
        isCalm = true
        note("calm")
        let old = devices
        // Nothing comes after it, so nothing names what is missing.
        if World.only != nil { for d in old where isPresent(d) { try damage(d) } }
        func all(_ body: @escaping (Device) async throws -> Void) async throws {
            for d in old { try await tolerate(d) { try await body(d) } }
        }
        if leaves {
            if await bucket.keys.isEmpty {
                try await all { if try await !self.isAtOld($0) { try await self.pass($0, .now) } }
            }
            try await all { d in
                for _ in 0..<5 where try await self.isAtOld(d) { try await self.leave(d) }
                if d.damage.isEmpty, try await self.isAtOld(d) {
                    self.early.append("\(d.name) can't leave")
                }
            }
        }
        // A request to retire another device can still wait for its engine.
        for _ in 0..<3 { try await all { try await self.pass($0, .now) } }
        try await all { d in
            try await self.pass(d, .now)
            guard self.isPresent(d) else { return }
            for _ in 0..<6 where try await self.open(d).syncState().isRetired {
                try await self.ask(d, .rejoin)
                try await self.pass(d, .now)
            }
            if d.damage.isEmpty, try await self.open(d).syncState().isRetired {
                self.early.append("\(d.name) stays retired")
            }
        }
        if faults.contains("lost") {
            // What a user does whom fsck tells that the log has lost changes
            try await all { if !$0.damage.isEmpty, self.isPresent($0) { try await self.endRebuild($0) } }
        }
        try await all { try await self.repair($0) }
        for round in 0..<6 {
            clock += round % 2 == 0 ? 86_400_000 : 100_000
            if round == 5 { thrown = [:] }
            try await all { d in
                if self.random.chance(0.5) { self.close(d) }
                try await self.pass(d, .now)
            }
        }
        let here = startsLocal ? try await leaveOutStopped(old) : old
        // Every copy can be stopped by its damage.
        if here.isEmpty { return leftBehind }
        guard let new = try await addDevice() else {
            throw Impossible(what: "a new device can't join at the end")
        }
        for _ in 0..<3 { try await pass(new, .now) }
        try await all { try await self.pass($0, .now) }
        if faults.contains("lost") {
            try await all { if $0.isMended { try await self.rebuildAgain($0) } }
            for d in here where isPresent(d) && (d.damage.isEmpty || d.isMended) { checkNumbers(d) }
        }
        return try await compare(here, new)
    }

    /// Only one copy of a graph may go on, and the others say that they don't.
    private func leaveOutStopped(_ devices: [Device]) async throws -> [Device] {
        if claims.count > 1 { leftBehind.append("\(claims.count) copies went on") }
        var here: [Device] = []
        for d in devices {
            var takesPart = false
            try await tolerate(d) { takesPart = try await self.takesPart(d) }
            if takesPart {
                here.append(d)
                continue
            }
            count("devices that take no part: \(says(d) ?? "without a word")")
            if says(d) == nil, isPresent(d) {
                leftBehind.append("\(d.name) takes no part without a word after: \(d.damage)")
            }
        }
        return here
    }

    private func compare(_ old: [Device], _ new: Device) async throws -> [String] {
        var bad = leftBehind
        let sent = Set(
            select(new, "SELECT hex(id) FROM change WHERE length IS NOT NULL").map { $0[0] })
        func edits(_ ids: Set<String>) -> String {
            ids.map { "\($0.prefix(8))" }.sorted().joined(separator: ", ")
        }
        var kept: Set<String> = []
        let shown = tables(new)
        for (d, owed) in erased where !owed.isSubset(of: sent) {
            // The command had said that nothing is unsent.
            bad.append("\(d.name) is erased with \(edits(owed.subtracting(sent))) "
                + "after: \(d.damage)")
        }
        for d in old {
            let held = held(d), says = says(d)
            kept.formUnion(held)
            let unsent = held.subtracting(sent)
            guard !d.damage.isEmpty else {
                if !unsent.isEmpty { bad.append("\(d.name) hasn't sent \(edits(unsent))") }
                if tables(d) != shown { bad.append("\(d.name) shows something else") }
                // Another device's damage can be the reason.
                if let says { count("whole devices that say something: \(says)") }
                continue
            }
            if faults.contains("lost") {
                let taken = Set(select(d, "SELECT hex(id) FROM change WHERE not_sent = 0").map { $0[0] })
                let wrong = taken.intersection(unsent)
                if !wrong.isEmpty {
                    bad.append("\(d.name) takes \(edits(wrong)) for sent after: \(d.damage)")
                }
            }
            if d.isMended { bad += wrongAfterRebuild(d, sent: sent, shown: shown) }
            let what = d.damage.count == 1 ? d.damage[0] : "several"
            let gone = d.owes.subtracting(held).subtracting(sent)
            if !gone.isEmpty { bad.append("\(d.name) lost \(edits(gone)) after: \(d.damage)") }
            var end = "nothing is wrong"
            if !unsent.isEmpty {
                let last = select(
                    d,
                    """
                    SELECT hex(id) FROM change NOT INDEXED WHERE device =
                      (SELECT value FROM meta WHERE key = 'device_id') ORDER BY n DESC LIMIT 1
                    """).first?[0]
                end = (unsent.contains(last ?? "") ? "its last" : "an") + " edit isn't sent"
                if says == nil {
                    bad.append("\(d.name) keeps \(edits(unsent)) without a word after: \(d.damage)")
                }
            } else if !sent.isSubset(of: held) {
                end = "it lacks a change"
            } else if tables(d) != shown { end = "it shows something else" }
            count("END \(what): \(end), \(says.map { "it says: \($0)" } ?? "without a word")")
        }
        // What no log holds any more can't arrive.
        for (id, edit) in made where !sent.contains(id) {
            if !kept.contains(id) { count("edits that no log holds any more") }
            mayBeLost.formUnion(edit.added)
        }
        let removals = made.filter { sent.contains($0.key) }.map(\.value)
        let isWhole = Dictionary(uniqueKeysWithValues: old.map { ($0.name, $0.damage.isEmpty) })
        let removedForAll = removals.reduce(into: Set<Int>()) { $0.formUnion($1.removed) }
        let removedByWhole = removals
            .filter { isWhole[$0.device] == true || faults.contains("lost") && $0.isFromWhole }
            .reduce(into: Set<Int>()) { $0.formUnion($1.removed) }
        let view = try await facts(new)
        let gone = added.subtracting(removedForAll).subtracting(mayBeLost).subtracting(view)
        if !gone.isEmpty { bad.append("all lack \(list(gone)), which nobody removed") }
        var back = view.intersection(removedForAll).subtracting(view.compactMap { nodeOf[$0] })
        for (edge, fact) in edges where view.contains(fact) {
            back.subtract([edge.source, edge.label, edge.sink].compactMap { nodes[$0] })
        }
        back.subtract(back.intersection(Set(nodes.values)).subtracting(sawAdd))
        if !back.isDisjoint(with: removedByWhole), !faults.contains("restore") {
            bad.append("all show removed \(list(back.intersection(removedByWhole)))")
        }
        if !back.isEmpty { count("runs in which a removal on a damaged device has no effect") }
        let lacking = try await blobsLacking(new)
        if !lacking.isEmpty {
            // Only a damaged device had it.
            let isSaid = stops.values.contains { $0.contains("file missing") }
            if faults.contains("files") { count("runs in which the bucket has lost a file") }
            count("runs in which a file is lost, "
                + (isSaid ? "and a device says so" : "without a word"))
            if !isSaid, !faults.contains("files") {
                bad.append("the bucket lacks the data \(list(lacking))")
            }
        }
        for text in early {
            let names = Set(text.split { !$0.isLetter && !$0.isNumber }.map(String.init))
            if old.contains(where: { !$0.damage.isEmpty && names.contains($0.name) }) {
                count("beside damage: " + text.replacing(#/[0-9]+/#, with: "#").prefix(70))
            } else {
                bad.append(text)
            }
        }
        return bad
    }

    /// How many changes this device holds although it knows that the bucket lacks them
    func heldAndMissing(_ d: Device) -> Int {
        select(
            d,
            """
            SELECT count(*) FROM sync_state s, json_each(s.value) r
              JOIN change c ON c.n BETWEEN r.value ->> 0 AND r.value ->> 1
            WHERE s.key = 'missing_changes' AND c.state <> 0
            """
        ).first.flatMap { Int($0[0]) } ?? 0
    }

    /// What a user can see at the end
    private func says(_ d: Device) -> String? {
        if let error = thrown[d.name] { return "fails, \(error)" }
        return (stops[d.name] ?? refusals[d.name]).map {
            String($0.replacing(#/[0-9a-f]{6,}/#, with: "…").prefix(110))
        }
    }
}
