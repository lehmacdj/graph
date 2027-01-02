import CSQLite
import Foundation
import OSLog

/// A value in a SQLite column or parameter.
package enum SQLValue: Hashable {
    case integer(Int64)
    case text(String)
    case blob(Data)
    case null

    package var int64: Int64? { if case .integer(let v) = self { v } else { nil } }
    /// Integers are stored as the bit pattern of the unsigned value.
    package var uint64: UInt64? { int64.map { UInt64(bitPattern: $0) } }
    package var text: String? { if case .text(let v) = self { v } else { nil } }
    package var blob: Data? { if case .blob(let v) = self { v } else { nil } }

    package static func uint(_ value: UInt64) -> SQLValue { .integer(Int64(bitPattern: value)) }
}

package protocol SQLBindable {
    var sqlValue: SQLValue { get }
}

extension SQLValue: SQLBindable { package var sqlValue: SQLValue { self } }
extension String: SQLBindable { package var sqlValue: SQLValue { .text(self) } }
extension Data: SQLBindable { package var sqlValue: SQLValue { .blob(self) } }
extension Int64: SQLBindable { package var sqlValue: SQLValue { .integer(self) } }
extension Int: SQLBindable { package var sqlValue: SQLValue { .integer(Int64(self)) } }
extension UInt64: SQLBindable { package var sqlValue: SQLValue { .uint(self) } }
extension DeviceID: SQLBindable { package var sqlValue: SQLValue { .blob(bytes) } }
extension ChangeID: SQLBindable { package var sqlValue: SQLValue { .blob(bytes) } }
extension GraphID: SQLBindable { package var sqlValue: SQLValue { .blob(bytes) } }

/// One row of a result.
package struct SQLRow {
    package let values: [SQLValue]

    package subscript(_ index: Int) -> SQLValue { values[index] }

    package func text(_ i: Int) -> String { values[i].text ?? "" }
    package func uint(_ i: Int) -> UInt64 { values[i].uint64 ?? 0 }
    package func int(_ i: Int) -> Int64 { values[i].int64 ?? 0 }
    package func blob(_ i: Int) -> Data { values[i].blob ?? Data() }
}

private let transient = unsafeBitCast(-1, to: sqlite3_destructor_type.self)


/// A single SQLite connection with a statement cache. Not thread-safe: the
/// owner (the store actor) serializes all use.
package final class SQLiteConnection {
    private static let logger = Logger(subsystem: "io.github.lehmacdj.graph", category: "sqlite")
    /// In milliseconds.
    private static let busyTimeout: Int32 = 5_000
    private let handle: OpaquePointer
    private var statements: [String: OpaquePointer] = [:]
    let path: String
    /// The engine lock of the graph, for a connection of whoever holds that lock. It is let go
    /// once the database is closed, and not before: a close moves the WAL into the database and
    /// removes the `-wal` and `-shm` by their path, and whoever gets the lock next may have
    /// waited for it to move the directory away. The connection closes when the last one lets
    /// go of it, which can be a task that nobody waits for, so nobody else can keep that order.
    package var engineLock: EngineLock?
    /// Whether the body of a transaction runs, in which every statement has to be.
    private var isInBody = false
    /// The last error of a statement in it.
    private var failure: GraphStoreError?
    /// Whether a part of it that failed couldn't be undone.
    private var isHalfUndone = false

    /// - Parameter isReadOnly: whether nothing writes the database through this connection, which
    ///   otherwise moves the WAL into it if it is the last one to close.
    package init(
        path: String, create: Bool, isReadOnly: Bool = false
    ) throws(GraphStoreError) {
        self.path = path
        var db: OpaquePointer?
        let flags = (isReadOnly ? SQLITE_OPEN_READONLY : SQLITE_OPEN_READWRITE)
            | SQLITE_OPEN_NOMUTEX | (create ? SQLITE_OPEN_CREATE : 0)
        let rc = sqlite3_open_v2(path, &db, flags, nil)
        guard rc == SQLITE_OK, let db else {
            let message = db.map { String(cString: sqlite3_errmsg($0)) } ?? ""
            if let db { sqlite3_close_v2(db) }
            throw .sqlite(code: rc, message: message, context: "opening \(path)")
        }
        handle = db
        sqlite3_extended_result_codes(db, 1)
        sqlite3_busy_timeout(db, Self.busyTimeout)
    }

    deinit {
        for statement in statements.values { sqlite3_finalize(statement) }
        sqlite3_close_v2(handle)
        engineLock = nil
    }

    /// Statements with parameters or results run so far (counted work, for tests).
    package private(set) var statementsRun = 0

    /// The steps of SQLite's virtual machine for these statements (counted work, for tests).
    package var stepsRun: Int {
        statements.values.reduce(0) { $0 + Int(sqlite3_stmt_status($1, SQLITE_STMTSTATUS_VM_STEP, 0)) }
    }

    /// The user isn't shown the statement, so the system's log keeps it. It has no values
    /// of the graph, which are parameters.
    private func error(_ rc: Int32, _ context: String) -> GraphStoreError {
        let message = String(cString: sqlite3_errmsg(handle))
        Self.logger.info("sqlite-error \(rc): \(message, privacy: .public); in \(context, privacy: .public)")
        let error = GraphStoreError.sqlite(code: rc, message: message, context: context)
        if isInBody { failure = error }
        return error
    }

    /// Runs the body of a transaction that has begun.
    private func inBody<T>(_ body: () throws -> T) throws -> T {
        isInBody = true
        defer { (isInBody, failure, isHalfUndone) = (false, nil, false) }
        let result = Result { try body() }
        try checkBody()
        return try result.get()
    }

    /// Comes before each statement and at the end of a body. SQLite can end the whole transaction by
    /// itself, as when the disk is full or fails. What ran after that would be written at once, without
    /// the rest, so nothing runs anymore, whoever has caught the error.
    private func checkBody() throws(GraphStoreError) {
        guard isInBody, isHalfUndone || !isInTransaction else { return }
        throw failure ?? .sqlite(
            code: SQLITE_ABORT, message: "abort due to ROLLBACK", context: "the body of a transaction")
    }

    /// Runs one or more statements without parameters.
    package func execute(_ sql: String) throws(GraphStoreError) {
        try checkBody()
        let rc = sqlite3_exec(handle, sql, nil, nil, nil)
        guard rc == SQLITE_OK else { throw error(rc, sql) }
    }

    private func prepared(_ sql: String) throws(GraphStoreError) -> OpaquePointer {
        if let statement = statements[sql] { return statement }
        let statement = try prepare(sql)
        statements[sql] = statement
        return statement
    }

    private func prepare(_ sql: String) throws(GraphStoreError) -> OpaquePointer {
        var statement: OpaquePointer?
        let rc = sqlite3_prepare_v3(
            handle, sql, -1, UInt32(SQLITE_PREPARE_PERSISTENT), &statement, nil)
        guard rc == SQLITE_OK, let statement else { throw error(rc, sql) }
        return statement
    }

    /// Runs a statement, calling `row` for each result row.
    package func forEach(
        _ sql: String, _ arguments: [any SQLBindable] = [],
        _ row: (SQLRow) throws -> Void
    ) throws {
        try checkBody()
        let statement = try prepared(sql)
        statementsRun += 1
        defer {
            sqlite3_reset(statement)
            sqlite3_clear_bindings(statement)
        }
        try bind(arguments, to: statement, sql)
        while let values = try step(statement, sql) { try row(values) }
    }

    private func bind(
        _ arguments: [any SQLBindable], to statement: OpaquePointer, _ sql: String
    ) throws(GraphStoreError) {
        for (i, argument) in arguments.enumerated() {
            let index = Int32(i + 1)
            let rc: Int32
            switch argument.sqlValue {
            case .integer(let v): rc = sqlite3_bind_int64(statement, index, v)
            case .text(let v):
                // With its explicit byte length, never up to a NUL.
                // (A null pointer would bind NULL, so empty text binds "".)
                var text = v
                rc = text.withUTF8 { utf8 in
                    utf8.withMemoryRebound(to: CChar.self) { chars in
                        if let base = chars.baseAddress, !chars.isEmpty {
                            sqlite3_bind_text(
                                statement, index, base, Int32(chars.count), transient)
                        } else {
                            sqlite3_bind_text(statement, index, "", 0, transient)
                        }
                    }
                }
            case .blob(let v):
                rc = v.isEmpty
                    ? sqlite3_bind_zeroblob(statement, index, 0)
                    : v.withUnsafeBytes {
                        sqlite3_bind_blob(statement, index, $0.baseAddress, Int32($0.count), transient)
                    }
            case .null: rc = sqlite3_bind_null(statement, index)
            }
            guard rc == SQLITE_OK else { throw error(rc, sql) }
        }
    }

    /// The next row, or nil after the last one.
    private func step(_ statement: OpaquePointer, _ sql: String) throws(GraphStoreError) -> SQLRow? {
        try checkBody()
        let rc = sqlite3_step(statement)
        if rc == SQLITE_DONE { return nil }
        guard rc == SQLITE_ROW else { throw error(rc, sql) }
        let columns = sqlite3_column_count(statement)
        var values: [SQLValue] = []
        values.reserveCapacity(Int(columns))
        for c in 0..<columns {
            switch sqlite3_column_type(statement, c) {
            case SQLITE_INTEGER:
                values.append(.integer(sqlite3_column_int64(statement, c)))
            case SQLITE_TEXT:
                let count = Int(sqlite3_column_bytes(statement, c))
                let text = sqlite3_column_text(statement, c)
                values.append(.text(count == 0 || text == nil ? "" : String(
                    decoding: UnsafeBufferPointer(start: text, count: count), as: UTF8.self)))
            case SQLITE_BLOB:
                let count = Int(sqlite3_column_bytes(statement, c))
                if count == 0 {
                    values.append(.blob(Data()))
                } else if let bytes = sqlite3_column_blob(statement, c) {
                    values.append(.blob(Data(bytes: bytes, count: count)))
                } else {
                    throw error(sqlite3_errcode(handle), sql)
                }
            case SQLITE_NULL:
                values.append(.null)
            default:
                // No table has a real number, but damage can make any.
                let number = sqlite3_column_double(statement, c).rounded(.towardZero)
                values.append(Int64(exactly: number).map(SQLValue.integer) ?? .null)
            }
        }
        return SQLRow(values: values)
    }

    /// Reads the rows of a statement one by one, while other statements run.
    package final class Cursor {
        private let connection: SQLiteConnection
        private let sql: String
        private let statement: OpaquePointer

        fileprivate init(_ connection: SQLiteConnection, _ sql: String) throws(GraphStoreError) {
            (self.connection, self.sql) = (connection, sql)
            try connection.checkBody()
            statement = try connection.prepare(sql)
        }

        deinit { sqlite3_finalize(statement) }

        /// Nil after the last one. Not to be called again after that, or after an error.
        package func next() throws(GraphStoreError) -> SQLRow? {
            try connection.step(statement, sql)
        }
    }

    package func cursor(_ sql: String) throws(GraphStoreError) -> Cursor { try Cursor(self, sql) }

    package func rows(_ sql: String, _ arguments: [any SQLBindable] = []) throws -> [SQLRow] {
        var result: [SQLRow] = []
        try forEach(sql, arguments) { result.append($0) }
        return result
    }

    package func row(_ sql: String, _ arguments: [any SQLBindable] = []) throws -> SQLRow? {
        var result: SQLRow?
        try forEach(sql, arguments) { if result == nil { result = $0 } }
        return result
    }

    package func run(_ sql: String, _ arguments: [any SQLBindable] = []) throws {
        try forEach(sql, arguments) { _ in }
    }

    package var changes: Int { Int(sqlite3_changes(handle)) }

    /// Runs `body` in a transaction started with `BEGIN IMMEDIATE`, so that
    /// the write lock is taken (waiting up to the busy timeout) before
    /// anything is read.
    package func immediateTransaction<T>(_ body: () throws -> T) throws -> T {
        try execute(Self.beginImmediate)
        return try finishTransaction(body)
    }

    private static let beginImmediate = "BEGIN IMMEDIATE"

    /// Begins such a transaction, of which ``finishTransaction(_:)`` runs the rest, unless
    /// another program has one, for which this doesn't wait.
    /// - Returns: whether it has begun.
    package func beginIfFree() throws(GraphStoreError) -> Bool {
        sqlite3_busy_timeout(handle, 0)
        defer { sqlite3_busy_timeout(handle, Self.busyTimeout) }
        let rc = sqlite3_exec(handle, Self.beginImmediate, nil, nil, nil)
        if rc & 0xff == SQLITE_BUSY { return false }
        guard rc == SQLITE_OK else { throw error(rc, Self.beginImmediate) }
        return true
    }

    /// Commits the transaction that has begun after `body`, or rolls it back if that throws.
    package func finishTransaction<T>(_ body: () throws -> T) throws -> T {
        do {
            let result = try inBody(body)
            try execute("COMMIT")
            return result
        } catch {
            try? execute("ROLLBACK")
            throw error
        }
    }

    /// Runs `body` within a transaction. If it throws, only its own writes are
    /// undone, or the whole transaction fails if that isn't possible.
    package func savepoint<T>(_ body: () throws -> T) throws -> T {
        try execute("SAVEPOINT part")
        do {
            let result = try body()
            try execute("RELEASE part")
            return result
        } catch {
            do { try execute("ROLLBACK TO part; RELEASE part") } catch { isHalfUndone = isInBody }
            throw error
        }
    }

    package var isInTransaction: Bool { sqlite3_get_autocommit(handle) == 0 }

    /// A read transaction, for a consistent snapshot across several queries.
    package func readTransaction<T>(_ body: () throws -> T) throws -> T {
        try execute("BEGIN DEFERRED")
        defer { try? execute("COMMIT") }
        return try inBody(body)
    }
}
