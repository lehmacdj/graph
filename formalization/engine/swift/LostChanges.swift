import CSQLite
import Foundation
import GraphLogStore
import GraphStore
import GraphSync

/// Logs that lose changes around rebuilds that are killed. Whatever is lost, a rebuild that has
/// begun ends, no other edit is lost, and once it has ended, the device sends and shows what
/// all others do, even if it says that something was lost.
extension World {
    func loseAndRebuild(_ d: Device) async throws {
        guard isPresent(d), try await takesPart(d) else { return }
        if random.chance(0.2) {
            makesLarge = true
            try await edit(d)
            makesLarge = false
        }
        d.isMended = false
        d.namedLoss = false
        // A sound rebuild refuses before it has begun, so that needs damage or a kill first.
        switch Double.random(in: 0..<1, using: &random) {
        case ..<0.45: break
        case ..<0.9:
            try damageFacts(d, isFound: true)
            for _ in 0..<[1, 1, 1, 2].randomElement(using: &random)! { try loseChange(d) }
        default:
            if random.chance(0.4) { try damageFacts(d) }
            for _ in 0..<[1, 1, 2].randomElement(using: &random)! { try loseChange(d) }
        }
        if random.chance(0.15), try await canWrite(d) {
            note("\(d.name) is used before its rebuild")
            count("edits between a loss and the rebuild")
            try await edit(d)
        }
        for _ in 0..<Int.random(in: 0...3, using: &random) {
            guard try await rebuildUntilKilled(d) else { break }
            // What it gave up, it has said in the same transaction.
            if try await saysLost(d) { d.namedLoss = false }
            if random.chance(0.6) { try loseChange(d) }
            if random.chance(0.25) { try damageFacts(d) }
            if random.chance(0.3) { try await edit(d) }
            // The engine also ends a rebuild that has begun.
            if random.chance(0.3) { try await tolerate(d) { try await self.pass(d, .now) } }
        }
        try await endRebuild(d)
        for _ in 0..<Int.random(in: 0...3, using: &random) { try await edit(d) }
        if random.chance(0.4) { try await ask(d) }
    }

    /// Whether something says of a new edit that a segment has it, which is so for a lost change.
    func checkNumber(_ d: Device) {
        let number = "(SELECT max(n) FROM change WHERE not_sent = 1)"
        if rows(d, "SELECT 1 FROM segment_change WHERE change = \(number)") != "[]" {
            note("\(d.name)'s edit has a number that a segment names")
            leftBehind.append("\(d.name)'s edit has a number that a segment names, after \(d.damage)")
        }
    }

    private func saysLost(_ d: Device) async throws -> Bool {
        try await open(d).notices().contains { $0.hasPrefix("changes lost") }
    }

    /// Whether each number that was ever given has a change or was given up. Only damage takes
    /// a change out of the log.
    func checkNumbers(_ d: Device) {
        let numbers = rows(d, """
            SELECT max((SELECT max(seq) FROM sqlite_sequence WHERE name = 'change'),
                       (SELECT max(n) FROM change))
              - (SELECT count(*) FROM change NOT INDEXED)
              - coalesce((SELECT CAST(value AS INTEGER) FROM meta WHERE key = 'given_up'), 0)
              WHERE EXISTS (SELECT 1 FROM change)
            """)
        if numbers != "[]", numbers != "[0]" {
            leftBehind.append("\(d.name) counts \(numbers) lost changes after \(d.damage)")
        }
        count("comparisons of the numbers")
    }

    private func isRebuilding(_ d: Device) -> Bool {
        rows(d, "SELECT value FROM meta WHERE key = 'maintenance'").contains("rebuilding")
    }

    /// Once a rebuild has cured a loss and the engine has fetched what the bucket has, nothing may
    /// refuse the next one.
    func rebuildAgain(_ d: Device) async throws {
        do {
            _ = try await open(d).rebuildFromLog()
            count("second rebuilds")
        } catch {
            leftBehind.append("\(d.name) refuses a second rebuild after \(d.damage): \(error)")
        }
    }

    func endRebuild(_ d: Device) async throws {
        if faults.contains("trace") {
            note("changes " + rows(d, "SELECT n, lower(substr(hex(id), 1, 8)), state FROM change")
                + " segments " + rows(d, "SELECT segment, change FROM segment_change"))
        }
        let hadBegun = isRebuilding(d)
        do {
            let lost = try await open(d).rebuildFromLog()
            d.isMended = true
            checkNumbers(d)
            if d.namedLoss, try await !saysLost(d) {
                leftBehind.append("\(d.name) doesn't say what it lost after \(d.damage)")
            }
            note("\(d.name) is rebuilt, and has lost \(lost)")
            count("rebuilds that \(hadBegun ? "go on" : "begin") and end, "
                + (lost ? "and say that changes are lost" : "with nothing lost"))
        } catch {
            note("\(d.name) can't be rebuilt: \(error)")
            if d.damage.contains(where: { $0.hasPrefix("an empty page") }),
                "\(error)".contains("(database-damaged)") {
                // Not every page can be emptied that SQLite can't read, and this says so.
                count("rebuilds that an empty page stops")
            } else if hadBegun || isRebuilding(d) {
                leftBehind.append("\(d.name) is stuck in a rebuild after \(d.damage): \(error)")
            } else {
                d.wasRefused = true
                let code = "\(error)".matches(of: #/\([a-z]+(-[a-z]+)+\)/#).map { "\($0.0)" }
                count("rebuilds that are refused \(Set(code).sorted())")
            }
        }
    }

    /// Rebuilds, and goes back to where the database was after one of the transactions before
    /// the last. False if there is none.
    private func rebuildUntilKilled(_ d: Device) async throws -> Bool {
        close(d)
        checkpoint(d)
        let to = root.appending(path: "killed-\(UUID())")
        try copyGraph(d.directory, to: to)
        let path = databasePath(d)
        guard FileManager.default.contents(atPath: path + "-wal")?.isEmpty ?? true else {
            throw Impossible(what: "the WAL of \(d.name) isn't empty")
        }
        let store = try open(d)
        _ = try? await store.rebuildFromLog()
        let wal = FileManager.default.contents(atPath: path + "-wal") ?? Data()
        let isWhole = FileManager.default.contentsEqual(
            atPath: path, andPath: to.appending(path: "graph.sqlite3").path)
        let ends = World.commits(in: wal).dropLast()
        guard isWhole, let end = ends.randomElement(using: &random) else {
            count(isWhole ? "rebuilds of one transaction or none" : "rebuilds with a checkpoint")
            return false
        }
        (d.engine, d.store, d.directory) = (nil, nil, to)
        try? FileManager.default.removeItem(atPath: databasePath(d) + "-shm")
        try wal.prefix(end).write(to: URL(filePath: databasePath(d) + "-wal"))
        note("\(d.name)'s rebuild is killed after \(ends.firstIndex(of: end)! + 1) of "
            + "\(ends.count + 1) transactions")
        count("rebuilds that are killed \(isRebuilding(d) ? "after they began" : "before")")
        return true
    }

    /// Where each transaction ends
    private static func commits(in wal: Data) -> [Int] {
        func number(_ at: Int) -> Int { wal[at..<at + 4].reduce(0) { $0 << 8 | Int($1) } }
        guard wal.count > 32 else { return [] }
        let size = 24 + number(8)
        return stride(from: 32, through: wal.count - size, by: size)
            .filter { number($0 + 4) != 0 }.map { $0 + size }
    }

    private func loseChange(_ d: Device) throws {
        let ids = Dictionary(
            select(d, "SELECT hex(id), n FROM change NOT INDEXED WHERE state <> 0")
                .map { ($0[0], $0[1]) }, uniquingKeysWith: { $1 })
        func those(_ wanted: (Edit) -> Bool) -> [String] {
            ids.filter { made[$0.key].map(wanted) ?? false }.map(\.value).sorted()
        }
        let removedFacts = removed
        func numbers(_ sql: String) -> [String] {
            select(d, "SELECT n FROM change c WHERE state <> 0 AND \(sql) ORDER BY n").map { $0[0] }
        }
        let named = ["edge", "node", "data", "tombstone"]
            .map { "n NOT IN (SELECT change FROM \($0))" }.joined(separator: " AND ")
        let kinds: [(String, [String])] = [
            ("the newest change", numbers("n = (SELECT max(n) FROM change)")),
            ("the newest change", numbers("n = (SELECT max(n) FROM change)")),
            ("a change in the middle", numbers("n < (SELECT max(n) FROM change)")),
            ("an unsent change", numbers("not_sent = 1")),
            ("an add whose removal is there", those { !$0.added.isDisjoint(with: removedFacts) }),
            ("a removal", those { !$0.removed.isEmpty }),
            ("a change that only a segment names", numbers(
                """
                n IN (SELECT change FROM segment_change) AND \(named)
                  AND n NOT IN (SELECT previous FROM change WHERE previous IS NOT NULL)
                """)),
            ("a change that another names", numbers("n IN (SELECT previous FROM change)")),
            ("a change in parts", numbers("n IN (SELECT change FROM change_part)")),
        ].filter { !$0.1.isEmpty }
        guard let (what, rows) = kinds.randomElement(using: &random),
            let n = rows.randomElement(using: &random), let id = ids.first(where: { $0.value == n })
        else { return }
        let hasParts = !numbers("n = \(n) AND n IN (SELECT change FROM change_part)").isEmpty
        let losesParts = hasParts && random.chance(0.5)
        let isNamed = ["edge", "node", "data", "tombstone", "segment_change", "change_part"]
            .contains { $0 != "change_part" || !losesParts
                ? !select(d, "SELECT 1 FROM \($0) WHERE change = \(n) LIMIT 1").isEmpty : false }
            || !numbers("previous = \(n)").isEmpty
        d.namedLoss = true
        try owing(d, but: id.key) {
            try change(d, "DELETE FROM change WHERE n = \(n);"
                + (losesParts ? "DELETE FROM change_part WHERE change = \(n)" : ""))
            isDamaged(d, "\(what) is lost\(hasParts && !losesParts ? " without its parts" : "") "
                + (isRebuilding(d) ? "in a rebuild" : "before one"))
        }
        note("that is \(id.key.prefix(8).lowercased()), number \(n)\(isNamed ? ", still named" : "")")
    }

    /// What the device had to keep before the damage, it has to keep after it.
    private func owing(_ d: Device, but id: String? = nil, _ body: () throws -> Void) rethrows {
        var owes = held(d).union(d.owes)
        if let id { owes.remove(id) }
        try body()
        d.owes = owes
    }

    /// Damage of what a rebuild makes again
    /// - Parameter isFound: whether SQLite's check finds it
    private func damageFacts(_ d: Device, isFound: Bool = false) throws {
        try owing(d) {
            switch Double.random(in: (isFound ? 0.35 : 0)..<1, using: &random) {
            case ..<0.35:
                wanted = ["a row of ", "the id in a row", "the change in a row"]
                    .randomElement(using: &random)
                try damageRow(d)
            case ..<0.9:
                wanted = ["edge_slo", "node_n", "data_n"].randomElement(using: &random)
                try damageIndex(d)
            default: try emptyPage(d)
            }
            wanted = nil
        }
    }

    private func emptyPage(_ d: Device) throws {
        let names = ["edge", "edge_slo", "edge_los", "edge_ols", "node", "node_n", "data", "data_n"]
        let name = names.randomElement(using: &random)!
        close(d)
        checkpoint(d)
        guard let page = select(
            d, "SELECT rootpage FROM sqlite_schema WHERE name = '\(name)'").first.flatMap({ Int($0[0]) })
        else { return }
        let file = try FileHandle(forWritingTo: URL(filePath: databasePath(d)))
        try file.seek(toOffset: UInt64((page - 1) * 4096))
        try file.write(contentsOf: Data(count: 4096))
        try file.close()
        isDamaged(d, "an empty page of \(name)")
    }

    /// What is wrong at the end with a device whose last rebuild has ended
    func wrongAfterRebuild(_ d: Device, sent: Set<String>, shown: [String]) -> [String] {
        let held = held(d), unsent = held.subtracting(sent), lacking = sent.subtracting(held)
        func edits(_ ids: Set<String>) -> String {
            ids.map { $0.prefix(8).lowercased() }.sorted().joined(separator: ", ")
        }
        var wrong: [String] = []
        if isRebuilding(d) { wrong.append("is stuck") }
        if !unsent.isEmpty { wrong.append("hasn't sent \(edits(unsent))") }
        if !lacking.isDisjoint(with: made.keys) {
            wrong.append("lacks \(edits(lacking.intersection(made.keys)))")
        }
        if tables(d) != shown { wrong.append("shows something else") }
        let before = d.wasRefused ? " that came after a refused one" : ""
        return wrong.map { "\(d.name) \($0) after its rebuild\(before), after \(d.damage)" }
    }
}
