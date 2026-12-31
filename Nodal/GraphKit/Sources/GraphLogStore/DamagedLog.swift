import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// A change that the log of a damaged database had and that nothing can read any more.
public struct LostChange: Sendable, Equatable {
    /// Its number in that database.
    public var number: Int64
    /// Nil if nothing says it.
    public var id: ChangeID?
    /// Whether the bucket got it. Nil if nothing says it, as for a local graph.
    public var isUploaded: Bool?
    /// What the tables of that database still have of what it added. Later changes can have removed
    /// or replaced more of it. Nil if they have nothing of it, or can't be read.
    public var added: Added?

    public struct Added: Sendable, Equatable {
        public var nodes = 0
        public var edges = 0
        public var versionsOfData = 0
    }

    /// What names it to the user.
    public var name: String {
        id.map { "\($0.hex) (number \(number))" } ?? "with the number \(number)"
    }
}

/// What is lost of the log of a damaged database.
public struct LogLosses: Sendable, Equatable {
    public var changes: [LostChange] = []
    /// How many more there are that nothing names.
    public var unnamed = 0
    /// Whether there may be even more, since nothing says how many changes there were.
    public var mayBeMore = false

    public init() {}

    public var count: Int { changes.count + unnamed }
    public var isEmpty: Bool { count == 0 && !mayBeMore }
}

/// What can still be read of a graph whose database may be damaged anywhere
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding). It sees the graph as of one
/// moment, and writes nothing.
///
/// The bytes of a change decide what it is, whatever its row says besides, since its id is a hash
/// of them. They are read in the order of the table, from both ends, since a damaged key on the way
/// to a row hides it from a search by its number. Such a search is for what neither end reaches.
/// One task at a time may use it.
final class DamagedLog: @unchecked Sendable {
    /// A change that is whole.
    struct Change {
        fileprivate var row: Int64
        /// Another number that the index of the ids has for it. One of the two is damaged.
        fileprivate var otherNumber: Int64?
        var bytes: ByteSource
        var verdict: OperationVerdict
        var id: ChangeID
        /// The files that it names, if this program can tell.
        fileprivate var files: Set<ContentHash>
        /// False only if the bucket got it for sure.
        fileprivate var isOnlyHere: Bool
    }

    private let directory: URL
    private let db: SQLiteConnection
    private let itemCap: Int
    private var tables: LogTables { LogTables(db: db, itemCap: itemCap) }

    /// Nil if the database doesn't say it.
    let graph: GraphID?
    let device: DeviceID?
    let mode: LogStore.Mode?
    let remote: SyncRemote?
    let isRetired: Bool
    let isJoining: Bool
    let keepsAllFiles: Bool
    /// Whether no engine has begun to upload it yet, so that the bucket has nothing of it.
    let isBeforeFirstSync: Bool
    /// The files that neither this device nor the bucket had.
    let missingFiles: Set<ContentHash>
    /// How many bytes the database takes.
    let size: Int64

    /// SQLite's count of what others have written, at the moment that is read.
    private let version: Int64?
    /// Whether the numbers of changes are never given twice (see `LogTables.keepsNumbers`).
    private let keepsNumbers: Bool
    /// The highest number that a change ever had, if the database says it.
    private let highest: Int64?
    /// How many of the numbers a rebuild has given up already.
    private let givenUp: Int64
    /// No row takes fewer bytes, so a greater number is damage and says nothing of others.
    private let possible: Range<Int64>
    /// The numbers in the index of the ids, and whether all of it could be read.
    private let indexed: (numbers: RangeSet<Int64>, isAll: Bool)
    /// The number that it has for each id. A search by SQLite can't be trusted here: a damaged id is
    /// out of order, so the search can miss other ids, or give the number of the damaged one.
    private let numberInIndex: [ChangeID: Int64]
    /// Those that the index of what isn't uploaded names.
    private let unsent: RangeSet<Int64>
    /// Whether the marks in the table may say that something is uploaded which isn't.
    private let isRepairing: Bool
    /// Those that the bucket lacks, though they were uploaded.
    private let missing: RangeSet<Int64>

    /// The ways through the table that are left, and the one that is being read.
    private var orders = ["ASC", "DESC"]
    private var scan: SQLiteConnection.Cursor?
    private var isTableWhole = false
    /// What is to be searched for by its number after that.
    private var searches: RangeSet<Int64>?
    /// The numbers for which there is a row.
    private var rows = RangeSet<Int64>()
    /// Those that have given their own change.
    private var given = RangeSet<Int64>()
    /// Those that this device knows from other changes only.
    private var onlyNamed = RangeSet<Int64>()
    private var onlyNamedIDs: Set<ChangeID> = []
    /// The changes that were given out for which the index of the ids has another number.
    private var twoNumbers: [ChangeID: (row: Int64, index: Int64)] = [:]
    /// The bytes that are a change, though neither their row nor the index has its id.
    private var unnamed: [Change] = []
    /// What the rows that gave no change say of it.
    private var unread: [Int64: (id: ChangeID?, mark: Int64?)] = [:]
    /// The files that the changes name which were given out, each with whether one of these
    /// changes may be only here.
    private(set) var files: [ContentHash: Bool] = [:]

    /// Throws if the database can't be read at all.
    init(of directory: URL, itemCap: Int) throws {
        self.directory = directory
        self.itemCap = itemCap
        let path = directory.appending(path: LogStore.databaseFileName).path
        db = try SQLiteConnection(path: path, create: false, isReadOnly: true)
        // With the first, SQLite reads the tables that it can, whatever else is in the schema.
        try db.execute("PRAGMA writable_schema = ON; PRAGMA cache_size = -8000; BEGIN")
        try LogStore.checkVersion(db)
        _ = try db.row("SELECT 1 FROM change LIMIT 0")

        size = Self.size(of: path) + Self.size(of: path + "-wal")
        let (db, tables) = (db, LogTables(db: db, itemCap: itemCap))
        func value<T>(_ read: () throws -> T?) throws -> T? { try Self.unlessDamaged(read) ?? nil }
        version = try value { try Self.version(db) }
        graph = try value { try tables.graphID() }
        device = try value { try tables.deviceID() }
        mode = try value { try tables.mode() }
        remote = try value { try tables.remote(SyncStateKey.remote) }
        isRetired = try device.flatMap { device in
            try value { try tables.isRetired(device) }
        } ?? false
        isJoining = try value { try tables.maintenance() } == .joining
        keepsAllFiles = try value { try tables.meta("pin_all").int64 } == 1
        isBeforeFirstSync = try mode != .local
            && value { try tables.syncState(SyncStateKey.firstSyncPending) } != nil
        missingFiles = try value { try tables.missingFiles() } ?? []
        // Nil if the state can't be read
        isRepairing = try value { try tables.repairStage() == nil } != true
        missing = try value { try tables.ranges(SyncStateKey.missingChanges) } ?? RangeSet()

        /// - Returns: the numbers, and whether they are all. What is before and after a damaged
        ///   page is found from both ends.
        func all(
            _ columns: String, _ scans: [String], _ use: (SQLRow) -> Void = { _ in }
        ) throws -> (RangeSet<Int64>, Bool) {
            var (found, isAll): ([Int64], Bool) = ([], false)
            for scan in scans where !isAll {
                isAll = try Self.unlessDamaged {
                    try db.forEach("SELECT \(columns) FROM change \(scan)") {
                        found.append($0.int(0))
                        use($0)
                    }
                } != nil
            }
            var numbers = RangeSet<Int64>()
            for n in found.sorted() { numbers.insert(number: n) }
            return (numbers, isAll)
        }
        unsent = try all("n", Self.unsentScans).0
        var numberInIndex: [ChangeID: Int64] = [:]
        indexed = try all("n, id", Self.idScans) {
            if let id = $0[1].blob.flatMap(ChangeID.init(bytes:)) { numberInIndex[id] = $0.int(0) }
        }
        self.numberInIndex = numberInIndex
        keepsNumbers = try value { try tables.keepsNumbers() } ?? true
        func number(_ sql: String) throws -> Int64? { try value { try db.row(sql)?[0].int64 } }
        givenUp = try max(0, number("SELECT value FROM meta WHERE key = 'given_up'") ?? 0)
        let possible = 1..<(size / 32 + 2 + min(givenUp, size))
        self.possible = possible
        highest = try number(
            """
            SELECT max(seq) FROM sqlite_sequence WHERE name = 'change' AND typeof(seq) = 'integer'
            """
        ).flatMap { possible.contains($0) ? $0 : nil }
    }

    private static let idIndex = "sqlite_autoindex_change_1"
    /// The rows of the index of the ids in its order. See `idScans`.
    private static let ids = """
        INDEXED BY \(idIndex)
        WHERE id IS NOT NULL AND id < x'\(String(repeating: "ff", count: 17))'
        """

    // Through an index, from both ends. Each scan has a bound that no row reaches, at the end where
    // it stops: only when SQLite compares a row with a bound does it call a damaged length of 2 GiB
    // or more damage. Otherwise it says that memory is lacking (SQLITE_NOMEM), which must never
    // count as damage, since it can be true. A bound where a scan begins would make SQLite search
    // for the first row, and find none if the damage is on the way.
    private static let idScans = [
        "\(ids) ORDER BY id ASC", "INDEXED BY \(idIndex) WHERE id IS NOT NULL ORDER BY id DESC",
    ]
    private static let unsentScans = [("<= \(Int64.max)", "ASC"), (">= \(Int64.min)", "DESC")].map {
        "INDEXED BY change_not_sent WHERE not_sent = 1 AND n \($0) ORDER BY n \($1)"
    }

    /// SQLite's locks are those of the process, and closing the file would drop them, so nothing
    /// else opens it.
    private static func size(of path: String) -> Int64 {
        var status = stat()
        return stat(path, &status) == 0 ? Int64(status.st_size) : 0
    }

    private static func version(_ db: SQLiteConnection) throws -> Int64? {
        try db.row("PRAGMA data_version")?.int(0)
    }

    /// Whether another program has written into the database since the moment that this reads, or
    /// may have. Nothing can be read afterwards.
    func isChangedMeanwhile() -> Bool {
        try? db.execute("COMMIT")
        guard let version, let now = try? Self.version(db) else { return true }
        return now != version
    }

    /// How many bytes the largest change takes, if that is more than one row holds. What the rows
    /// say of the length can be anything.
    func largestChange() throws -> Int64 {
        let largest = try Self.unlessDamaged {
            try db.row(
                """
                SELECT max(size) FROM
                  (SELECT sum(octet_length(bytes)) AS size FROM change_part GROUP BY change)
                """)?.int(0)
        } ?? nil
        return min(largest ?? 0, size)
    }

    /// The change that this device wrote last, by its id.
    func previous() throws -> ChangeID? {
        let number = try Self.unlessDamaged { try tables.previous() } ?? nil
        guard let number else { return nil }
        for from in ["\(Self.ids) AND", "NOT INDEXED WHERE"] {
            let row = try Self.unlessDamaged {
                try db.row("SELECT id FROM change \(from) n = ?", [number])
            }
            if let id = row??[0].blob.flatMap(ChangeID.init(bytes:)) { return id }
        }
        return nil
    }

    // MARK: The changes

    private struct Row {
        static let columns = "n, id, state, not_sent, length, bytes"

        var number: Int64
        var id: ChangeID?
        /// Whether it only holds the place of a change that other changes name.
        var isOnlyNamed = false
        var mark: Int64?
        var bytes: Data?

        /// For a number without a row. A large change isn't in its row, and can be whole without it.
        init(number: Int64) { self.number = number }

        init(_ row: SQLRow) {
            number = row.int(0)
            id = row[1].blob.flatMap(ChangeID.init(bytes:))
            isOnlyNamed = row[2].int64 == ChangeState.named.rawValue && row[4] == .null
            mark = row[3].int64
            bytes = row[5].blob
        }
    }

    /// The next changes, about as many as fit into a transaction. Empty at the end.
    func nextChanges() throws -> [Change] {
        var (changes, size): ([Change], Int) = ([], 0)
        while changes.count < LogStore.batchCount, size < LogStore.batchSize,
            let row = try nextRow()
        {
            guard let change = try change(of: row) else { continue }
            changes.append(change)
            size += change.bytes.count
        }
        return changes
    }

    private func nextRow() throws -> Row? {
        while scan != nil || !orders.isEmpty {
            guard let current = scan else {
                let order = orders.removeFirst()
                scan = try Self.unlessDamaged {
                    try db.cursor(
                        "SELECT \(Row.columns) FROM change NOT INDEXED ORDER BY n \(order)")
                }
                continue
            }
            switch try Self.unlessDamaged({ try current.next() }) {
            case .some(let row?):
                rows.insert(number: row.int(0))
                return Row(row)
            case .some(nil): (scan, orders, isTableWhole) = (nil, [], true)
            case nil: scan = nil
            }
        }
        var left: RangeSet<Int64>
        if let searches { left = searches } else {
            let last = last(of: rows.union(indexed.numbers).union(unsent))
            left = RangeSet(1..<(max(last, highest ?? 0) + 1)).subtracting(rows)
        }
        guard let number = left.ranges.first?.first else {
            searches = left
            return nil
        }
        left.remove(contentsOf: number..<(number + 1))
        searches = left
        let row = try Self.unlessDamaged {
            try db.row("SELECT \(Row.columns) FROM change NOT INDEXED WHERE n = ?", [number])
        } ?? nil
        guard let row else { return Row(number: number) }
        rows.insert(number: number)
        return Row(row)
    }

    /// Nil if the row has none that is certain and wasn't given out yet.
    private func change(of row: Row) throws -> Change? {
        let number = row.number
        if given.contains(number) { return nil }
        let numberOfID = row.id.flatMap { numberInIndex[$0] }
        var unnamed: Change?
        var sources = [nil, number]
        if let numberOfID, numberOfID != number { sources.append(numberOfID) }
        for source in sources {
            let bytes = try source.map { source in
                try Self.unlessDamaged { try tables.parts(of: source, named: "\(source)") } ?? nil
            } ?? row.bytes.map { ByteSource($0) }
            guard let bytes, bytes.count > 0, var change = try read(bytes, row) else { continue }
            let indexed = numberInIndex[change.id]
            if indexed == number || indexed == nil && row.id == change.id {
                if twoNumbers.removeValue(forKey: change.id) == nil { return change }
                given.insert(number: number)
                return nil
            }
            if let indexed {
                if given.contains(indexed) || twoNumbers[change.id] != nil { break }
                twoNumbers[change.id] = (number, indexed)
                change.otherNumber = indexed
                change.isOnlyHere = change.isOnlyHere || !isUploaded(indexed, mark: row.mark)
                return change
            }
            unnamed = unnamed ?? change
        }
        if let unnamed { self.unnamed.append(unnamed) }
        if row.isOnlyNamed {
            onlyNamed.insert(number: number)
            if let id = row.id { onlyNamedIDs.insert(id) }
        }
        if row.id != nil || row.mark != nil { unread[number] = (row.id, row.mark) }
        return nil
    }

    /// Says what became of a change that was given out.
    /// - Parameter isNew: whether it wasn't there yet. Otherwise its row had another change,
    ///   which is lost.
    func note(_ change: Change, isNew: Bool) {
        guard isNew else {
            twoNumbers[change.id] = nil
            return
        }
        if change.otherNumber == nil { given.insert(number: change.row) }
        for file in change.files { files[file] = files[file] == true || change.isOnlyHere }
    }

    /// Of the changes that `nextChanges` left out, since the damage can be in the bytes or in the
    /// id: those that another change names. No damage gives bytes the id of a change that was
    /// there. The last ones come first, since a change names earlier ones.
    /// - Parameter take: stores a change. It returns whether that wasn't there yet.
    /// - Returns: whether there were any, so that these may name more.
    func takeNamedChanges(
        _ isNamed: (ChangeID) throws -> Bool, _ take: (Change) throws -> Bool
    ) throws -> Bool {
        let before = unnamed.count
        for i in unnamed.indices.reversed() where try isNamed(unnamed[i].id) {
            let change = unnamed.remove(at: i)
            note(change, isNew: try take(change))
        }
        return unnamed.count < before
    }

    private func last(of numbers: RangeSet<Int64>) -> Int64 {
        numbers.intersection(RangeSet(possible)).ranges.last?.last ?? 0
    }

    /// - Parameter isFound: whether the change was found, under whatever number.
    func losses(_ isFound: (ChangeID) throws -> Bool) throws -> LogLosses {
        // The ids for which no change was found, and the numbers that they had
        var lost: [Int64: ChangeID?] = [:]
        let explained = given.union(onlyNamed)
        for scan in Self.idScans {
            _ = try Self.unlessDamaged {
                try db.forEach("SELECT n, id FROM change \(scan)") {
                    let number = $0.int(0)
                    if possible.contains(number), !explained.contains(number),
                        let id = ChangeID(bytes: $0.blob(1)), !onlyNamedIDs.contains(id),
                        try !isFound(id)
                    {
                        lost[number] = id
                    }
                }
            }
        }
        // A row whose number is damaged is there already, by the one that the index has.
        let lostIDs = Set(lost.values.compactMap(\.self))
        var others = rows.subtracting(explained)
        for (row, index) in twoNumbers.values {
            for number in [row, index] { others.remove(contentsOf: number..<(number + 1)) }
        }
        if !indexed.isAll { others.formUnion(unsent.subtracting(explained)) }
        for number in others.intersection(RangeSet(possible)).ranges.joined()
        where lost[number] == nil {
            if let id = unread[number]?.id, !lostIDs.contains(id), try !isFound(id) {
                lost[number] = id
            } else if !indexed.isAll {
                lost[number] = .some(nil)
            }
        }

        // No program deletes a change, so there was one for every number up to the highest.
        // The number of one that is lost can be damaged, so it is the highest only without another.
        let lastLost = lost.keys.max() ?? 0
        let last = max(last(of: explained), highest ?? lastLost)
        let named = try numbersNamed(besides: lost, isFound)
        // Beyond the last, or of a row that seems to be only named
        func isDoubtful(_ number: Int64) -> Bool {
            !(1...max(last, 1)).contains(number) || onlyNamed.contains(number)
        }
        let there = explained.intersection(RangeSet(possible)).ranges.reduce(0) { $0 + $1.count }
            + twoNumbers.count
        var losses = LogLosses()
        if keepsNumbers {
            let unnamed = Int(last - givenUp) - there - lost.count
            losses.unnamed = max(0, unnamed)
            // Without a count that all the rest agrees with
            losses.mayBeMore = unnamed < named.count || named.contains(where: isDoubtful)
                || highest.map { $0 < max(last, lastLost) }
                    ?? (!isTableWhole && !indexed.isAll || !rows.isEmpty || !indexed.numbers.isEmpty)
        } else {
            // Nothing says of a gap whether a rebuild gave it up, unless something names it still.
            for number in named where !isDoubtful(number) { lost[number] = .some(nil) }
            losses.mayBeMore = !isTableWhole && !indexed.isAll
                || Int(last) > there + lost.count || named.contains(where: isDoubtful)
        }
        losses.changes = try lost.sorted { $0.key < $1.key }.map { number, id in
            let mark = unread[number]?.mark
            let isUploaded: Bool? =
                if mode == .local { nil }
                else if isUploaded(number, mark: mark) { true }
                else if mark ?? 0 != 0 || unsent.contains(number) { false }
                else { nil }
            return LostChange(
                number: number, id: id, isUploaded: isUploaded, added: try added(by: number))
        }
        return losses
    }

    private func added(by change: Int64) throws -> LostChange.Added? {
        func count(_ table: String) throws -> Int {
            try Self.unlessDamaged {
                Int(try db.row("SELECT count(*) FROM \(table) WHERE change = ?", [change])!.int(0))
            } ?? 0
        }
        let added = LostChange.Added(
            nodes: try count("node"), edges: try count("edge"), versionsOfData: try count("data"))
        return added == .init() ? nil : added
    }

    /// The numbers of changes that aren't there, though something names them. A rebuild in place
    /// refuses because of them, but any can itself be the damage. One that is no number is given
    /// as the greatest.
    private func numbersNamed(
        besides lost: [Int64: ChangeID?], _ isFound: (ChangeID) throws -> Bool
    ) throws -> Set<Int64> {
        var there = given
        for number in twoNumbers.values.flatMap({ [$0.row, $0.index] }) + lost.keys {
            there.insert(number: number)
        }
        var named: Set<Int64> = []
        for source in ["value FROM meta WHERE key = 'previous'"]
            + ["edge", "node", "data", "segment_change", "change_part"].map({ "DISTINCT change FROM \($0)" })
        {
            _ = try Self.unlessDamaged {
                try db.forEach("SELECT \(source)") {
                    let number = $0[0].int64 ?? .max
                    if !there.contains(number) { named.insert(number) }
                }
            }
        }
        // A change can also name one that this device never had, and its bytes say which.
        there.formUnion(onlyNamed)
        var previous: [(change: Int64, number: Int64)] = []
        _ = try Self.unlessDamaged {
            try db.forEach("SELECT n, previous FROM change NOT INDEXED WHERE previous IS NOT NULL") {
                let number = $0[1].int64 ?? .max
                if !there.contains(number) { previous.append(($0.int(0), number)) }
            }
        }
        for (change, number) in previous {
            let verdict = try Self.unlessDamaged {
                try tables.bytes(of: change).map { try LogOperation.read($0) { _, _ in } }
            } ?? nil
            if case .valid(_, let header)? = verdict, let id = header.previous, try !isFound(id) {
                named.insert(number)
            }
        }
        return named
    }

    /// Whether the bucket got this change for sure.
    private func isUploaded(_ number: Int64, mark: Int64?) -> Bool {
        mode == .synced && mark == 0 && !unsent.contains(number) && !isRepairing
            && !missing.contains(number)
    }

    /// Nil if these bytes are no change that anything could name.
    private func read(_ bytes: ByteSource, _ row: Row) throws -> Change? {
        var files: Set<ContentHash> = []
        let verdict = try Self.unlessDamaged {
            try LogOperation.read(bytes) { _, action in
                if case .setData(_, .content(let hash, _, inline: nil), _) = action {
                    files.insert(hash)
                }
            }
        }
        guard let verdict, let id = verdict.id else { return nil }
        // In a format that this program doesn't know, the fields can mean something else.
        if case .valid = verdict {} else { files = [] }
        return Change(
            row: row.number, bytes: bytes, verdict: verdict, id: id, files: files,
            isOnlyHere: !isUploaded(row.number, mark: row.mark))
    }

    /// Nil if damage keeps this from being read. SQLite says so in these ways, also of an index
    /// that is gone, of a page that the disk doesn't give back, and of a value that is longer than
    /// any that it stores.
    private static func unlessDamaged<T>(_ read: () throws -> T) throws -> T? {
        do {
            return try read()
        } catch GraphStoreError.sqlite(let code, _, _)
            where [
                1 /* SQLITE_ERROR */, 10 /* SQLITE_IOERR */, 11 /* SQLITE_CORRUPT */,
                18 /* SQLITE_TOOBIG */,
            ].contains(code & 0xff)
        {
            return nil
        } catch LogStoreError.damagedChange {
            return nil
        } catch GraphStoreError.missingMetadata {
            return nil
        } catch GraphStoreError.unknownMaintenance {
            return nil
        }
    }
}

extension RangeSet<Int64> {
    fileprivate mutating func insert(number: Int64) {
        // Only damage makes this one, and it has no range.
        if number < .max { insert(contentsOf: number..<(number + 1)) }
    }
}

extension LogStore {
    /// Stores what the log of another database of this graph has, by the rules for changes that
    /// arrive. Only for a new local graph that nobody else has yet.
    /// - Returns: how many changes, the files that they name (see `DamagedLog.files`), and what is
    ///   lost.
    func takeChanges(
        of log: DamagedLog
    ) async throws -> (count: Int, files: [ContentHash: Bool], losses: LogLosses) {
        func has(_ id: ChangeID, orNames: Bool) throws -> Bool {
            try db.row("SELECT state FROM change WHERE id = ?", [id]).map {
                orNames || $0.int(0) != ChangeState.named.rawValue
            } ?? false
        }
        func take(_ change: DamagedLog.Change) throws -> Bool {
            if try has(change.id, orNames: false) { return false }
            _ = try receive(change.bytes, change.verdict, change.id)
            return true
        }
        while case let changes = try log.nextChanges(), !changes.isEmpty {
            try Task.checkCancellation()
            try await transaction(by: .engine) {
                for change in changes { log.note(change, isNew: try take(change)) }
            }
        }
        while try await transaction(by: .engine, {
            try log.takeNamedChanges({ try has($0, orNames: true) }, take)
        }) { try Task.checkCancellation() }
        // Large ones for which there wasn't enough space
        if let error = await settleChanges(in: .pending, by: .engine).errors.first { throw error }
        let previous = try log.previous()
        let count = try await transaction(by: .engine, isFlushed: true) {
            // As every change of a local graph has it.
            try db.run("UPDATE change SET not_sent = 1 WHERE state <> 0")
            // Without it, the other devices couldn't notice if the change were lost.
            let row = try previous.flatMap {
                try db.row("SELECT n FROM change WHERE id = ? AND state <> 0", [$0])
            }
            if let row { try tables.setMeta("previous", row.int(0)) }
            if log.keepsAllFiles { try tables.setMeta("pin_all", 1) }
            return Int(try db.row("SELECT count(*) FROM change WHERE state <> 0")!.int(0))
        }
        return (count, log.files, try log.losses { try has($0, orNames: false) })
    }
}
