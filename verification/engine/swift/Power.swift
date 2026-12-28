import CSQLite
import Foundation
import GraphEncryption
import GraphLogStore

/// Kills beside the simulation: copies of a graph's directory that are made between two steps of
/// the program, without what a power failure takes. What the database then says of its files has
/// to be true (docs/storage-sync-next/blobs.md, The local store and Fetching).
extension World {
    var kills: URL { root.appending(path: "kills") }

    func watchFiles(seed: UInt64) throws {
        try FileManager.default.createDirectory(at: kills, withIntermediateDirectories: true)
        typealias Watch =
            @convention(c) (UnsafePointer<CChar>, UnsafePointer<CChar>, UInt64) -> Void
        unsafeBitCast(seeded("watch_files"), to: Watch.self)(root.path, kills.path, seed)
    }

    func copyGraph(_ from: URL, to: URL) throws {
        try FileManager.default.copyItem(at: from, to: to)
        guard faults.contains("kills") else { return }
        typealias Copied = @convention(c) (UnsafePointer<CChar>, UnsafePointer<CChar>) -> Void
        unsafeBitCast(seeded("copied_files"), to: Copied.self)(from.path, to.path)
    }

    private func seeded(_ function: String) -> UnsafeMutableRawPointer {
        guard let found = dlsym(UnsafeMutableRawPointer(bitPattern: -2), function) else {
            fatalError("libSeeded.dylib is older than this program")
        }
        return found
    }

    /// Looks at each of the copies.
    func checkKills() async throws {
        let stop = unsafeBitCast(seeded("stop_killing"), to: (@convention(c) () -> CInt).self)
        var gone = 0
        for kill in 0..<Int(stop()) {
            let graph = kills.appending(path: "\(kill)")
            let lost = try losses(kills.appending(path: "\(kill).lost"))
            count("kills" + (lost.isEmpty ? "" : " that take something of the files"))
            let isNamed = lost.contains { $0.path.contains("/") && !$0.path.contains(".tmp") }
            if gone < 6, isNamed {
                gone += 1
                try await goOn(with: graph, lost)
            }
            try check(graph, lost, "after a kill")
        }
        unsafeBitCast(seeded("stop_watching_files"), to: (@convention(c) () -> Void).self)()
    }

    private struct Loss { var isName: Bool, isGiven: Bool, path: String }

    private func losses(_ list: URL) throws -> [Loss] {
        try String(contentsOf: list, encoding: .utf8).split(separator: "\n").map {
            let parts = $0.split(separator: "\t")
            return Loss(
                isName: parts[0] == "name", isGiven: parts[1] == "given", path: String(parts[2]))
        }
    }

    /// The power stays on, and the program starts again. Only then does it fail.
    private func goOn(with kill: URL, _ lost: [Loss]) async throws {
        let d = newDevice()
        try FileManager.default.copyItem(at: kill, to: d.directory)
        guard LogStore.isGraph(d.directory) else { return }
        typealias GoOn = @convention(c) (
            UnsafePointer<CChar>, CInt, CInt, UnsafePointer<CChar>) -> Void
        let goOn = unsafeBitCast(seeded("go_on_after_kill"), to: GoOn.self)
        // The copy itself isn't a step of the program.
        try forget(d.directory)
        for loss in lost {
            goOn(d.directory.path, loss.isName ? 1 : 0, loss.isGiven ? 1 : 0, loss.path)
        }
        do {
            let store = try open(d)
            if random.chance(0.5), try await store.syncState().maintenance == nil {
                try await store.keepAllFiles(false)
                try await store.keepAllFiles(true)
            }
            let engine = try await engine(of: d, store)
            _ = try await engine.completeCycle(.now)
            _ = try await engine.serveWants()
        }
        let list = kills.appending(path: "\(d.name).lost")
        typealias List = @convention(c) (UnsafePointer<CChar>, UnsafePointer<CChar>) -> Void
        unsafeBitCast(seeded("list_losses"), to: List.self)(d.directory.path, list.path)
        close(d)
        count("programs that went on after a kill")
        try check(d.directory, losses(list), "when a program had gone on after a kill")
    }

    /// Everything below counts as written.
    private func forget(_ graph: URL) throws {
        let empty = root.appending(path: "empty")
        try FileManager.default.createDirectory(at: empty, withIntermediateDirectories: true)
        typealias Copied = @convention(c) (UnsafePointer<CChar>, UnsafePointer<CChar>) -> Void
        unsafeBitCast(seeded("copied_files"), to: Copied.self)(empty.path, graph.path)
    }

    private func remove(_ url: URL) throws { try FileManager.default.removeItem(at: url) }

    private func check(_ graph: URL, _ lost: [Loss], _ when: String) throws {
        for loss in lost where !loss.isName { truncate(graph.path + "/" + loss.path, 0) }
        // What came later can be there already.
        if random.chance(0.5) {
            for loss in lost where loss.isName { try? remove(graph.appending(path: loss.path)) }
        }
        // It was in memory.
        try? remove(graph.appending(path: "graph.sqlite3-shm"))
        func file(_ hash: String) -> URL {
            graph.appending(path: "blobs/\(hash.prefix(2))/\(hash)")
        }
        func isIntact(_ hash: String) -> Bool? {
            (try? Data(contentsOf: file(hash))).map { ContentHash(of: $0).hex == hash }
        }
        let names = try FileManager.default.subpathsOfDirectory(atPath: graph.path)
            .map { ($0 as NSString).lastPathComponent }.filter { $0.count == 64 }
        for name in names where isIntact(name) == false {
            early.append("\(when), a damaged file has a name, without \(lost.map(\.path))")
        }
        let path = graph.appending(path: "graph.sqlite3").path
        guard FileManager.default.fileExists(atPath: path) else { return }
        var db: OpaquePointer?
        defer { sqlite3_close(db) }
        guard sqlite3_open_v2(path, &db, SQLITE_OPEN_READWRITE, nil) == SQLITE_OK,
            let tables = column("SELECT name FROM sqlite_master", db)
        else { return early.append("\(when), a database can't be read") }
        // Otherwise its creation was interrupted.
        guard tables.contains("blob_want") else { return }
        let promises = [
            // The engine doesn't fetch it again.
            "counts as fetched": """
                SELECT lower(hex(hash)) FROM blob_want WHERE present_at IS NOT NULL
                """,
            // Nobody else has it.
            "belongs to an edit": """
                SELECT lower(hex(d.hash)) FROM data d JOIN change c ON c.n = d.change
                WHERE c.not_sent = 1 AND d.inline IS NULL AND d.hash IS NOT NULL
                  AND c.device = (SELECT value FROM meta WHERE key = 'device_id')
                """,
        ]
        for (what, query) in promises.sorted(by: { $0.key < $1.key }) {
            guard let hashes = column(query, db) else {
                early.append("\(when): \(String(cString: sqlite3_errmsg(db)))")
                continue
            }
            for hash in hashes {
                count("files of which one \(what), \(when)")
                guard isIntact(hash) != true else { continue }
                early.append("\(when), a file is \(isIntact(hash) == nil ? "gone" : "damaged") "
                    + "that \(what), without \(lost.map(\.path))")
            }
        }
    }

    /// Nil if the query fails.
    private func column(_ sql: String, _ db: OpaquePointer?) -> [String]? {
        var query: OpaquePointer?, values: [String] = []
        defer { sqlite3_finalize(query) }
        guard sqlite3_prepare_v2(db, sql, -1, &query, nil) == SQLITE_OK else { return nil }
        while true {
            switch sqlite3_step(query) {
            case SQLITE_ROW: values.append(String(cString: sqlite3_column_text(query, 0)))
            case SQLITE_DONE: return values
            default: return nil
            }
        }
    }
}
