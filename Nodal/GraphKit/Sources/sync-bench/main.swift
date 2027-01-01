#if os(macOS)
import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore
import GraphSync
import Synchronization

let usage = """
    usage: sync-bench <dir> make [--nodes N] [--files N] [--sizes MIN-MAX]
           sync-bench <dir> upload|join|edit [--answer MS] [--up MBIT] [--down MBIT]
                      [--offline FROM-TO] [--uploads N]

    make    a local graph <dir>/a, written as one change like an import, with 4 edges to a node;
            the sizes of its files (bytes) are spread evenly over their logarithms
    upload  syncs a with the empty bucket <dir>/bucket, or goes on if it was stopped
    join    makes the second device b, asks for one file, and then downloads all
    edit    edits a, and says when b has it: by itself, and when its user opens the app

    Each request takes --answer (75 ms), and its bytes the time on a line that all of a device
    share (0: no limit). Between the seconds --offline there is no connection. --uploads is how
    many files the engine uploads at once (0: as many as usual).
    """
var arguments = Array(CommandLine.arguments.dropFirst())
var values = ["--nodes": "30000", "--files": "24000", "--sizes": "10000-2000000",
    "--answer": "75", "--up": "0", "--down": "0", "--offline": "0-0", "--uploads": "0"]
while arguments.count >= 4, let value = arguments.popLast(), let name = arguments.popLast(),
    values.updateValue(value, forKey: name) != nil {}
let options = values.mapValues { $0.split(separator: "-").compactMap { Double($0) } }
guard arguments.count == 2, options.count == 8, !options.values.contains([]) else {
    print(usage)
    exit(2)
}
let directory = URL(filePath: arguments[0], directoryHint: .isDirectory)

/// Like a service over a line. FileSystemObjectStore keeps the objects.
final class Bucket: ObjectStore {
    let objects = FileSystemObjectStore(directory: directory.appending(path: "bucket"))
    let answer = Duration.milliseconds(options["--answer"]![0])
    /// In bytes a second.
    let speed = [true: options["--up"]![0] * 125_000, false: options["--down"]![0] * 125_000]
    let start = ContinuousClock.now
    /// When the line up (true) and that down are free again.
    private let free = Mutex([true: ContinuousClock.now, false: ContinuousClock.now])
    /// By kind, such as "PUT blobs": how many, their bytes, and when the last one ended.
    let requests = Mutex<[String: (count: Int, bytes: Int, last: Double)]>([:])
    var time: Double { start.duration(to: .now) / .seconds(1) }

    private func checkConnection() throws {
        if options["--offline"]![0]..<options["--offline"]![1] ~= time {
            throw ObjectStoreError.transport(code: -1009, description: "offline", request: "")
        }
    }

    private func transfer(_ bytes: Int, up isUp: Bool) async throws {
        var end = ContinuousClock.now
        for from in stride(from: 0, to: speed[isUp]! > 0 ? bytes : 0, by: 65_536) {
            end = free.withLock {
                $0[isUp] = max($0[isUp]!, end)
                    + .seconds(Double(min(bytes - from, 65_536)) / speed[isUp]!)
                return $0[isUp]!
            }
            try await Task.sleep(until: end, clock: .continuous)
            try checkConnection()
        }
    }

    private func request<T>(
        _ method: String, _ key: String, sends: Int = 0, _ body: () async throws -> T,
        receives: (T) -> Int = { _ in 0 }
    ) async throws -> T {
        let kind = "\(method) \(key.split(separator: "/").dropFirst().first ?? "all")"
        do {
            try checkConnection()
            try await transfer(sends, up: true)
            try await Task.sleep(for: answer)
            try checkConnection()
            let result = try await body()
            try await transfer(receives(result), up: false)
            count(kind, sends + receives(result))
            return result
        } catch {
            count("failed " + kind, 0)
            throw error
        }
    }

    private func count(_ kind: String, _ bytes: Int) {
        requests.withLock {
            $0[kind] = (($0[kind]?.count ?? 0) + 1, ($0[kind]?.bytes ?? 0) + bytes, time)
        }
    }

    func create() async throws { try await objects.create() }

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult {
        let size = switch content {
        case .data(let data): data.count
        case .file(let url): try url.resourceValues(forKeys: [.fileSizeKey]).fileSize!
        }
        return try await request("PUT", key, sends: size) {
            if condition == .none, try await objects.head(key) != nil { count("PUT again", size) }
            guard case .file(let url) = content else {
                return try await objects.put(key, content, if: condition)
            }
            // A link costs nothing, as the service's work isn't this device's. The engine only
            // takes away its own name of the file.
            let path = objects.directory.path + "/" + key.replacing("/", with: "%2F")
            unlink(path)
            guard link(url.path, path) == 0 else {
                throw GraphStoreError.fileSystem(path: path, errno: errno)
            }
            return .written(try await objects.head(key)!.etag)
        }
    }
    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        try await request("GET", key) {
            try await objects.get(key, unless: known, limit: limit)
        } receives: { if case .object(let object) = $0 { object.data.count } else { 0 } }
    }
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await request("GET", key) {
            try await objects.get(key, range: range, of: etag)
        } receives: { if case .bytes(let bytes) = $0 { bytes.count } else { 0 } }
    }
    func head(_ key: String) async throws -> ObjectInfo? {
        try await request("HEAD", key) { try await objects.head(key) }
    }
    func delete(_ key: String) async throws { try await objects.delete(key) }
    func list(
        prefix: String, delimiter: String?, startAfter: String?, continuationToken: String?,
        maxKeys: Int?
    ) async throws -> ListPage {
        try await request("LIST", prefix) {
            try await objects.list(
                prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: continuationToken, maxKeys: maxKeys)
        }
    }

    /// The time since the start, what this process has taken, and the requests.
    func report(_ what: String) {
        var info = rusage_info_v4()
        _ = withUnsafeMutablePointer(to: &info) {
            $0.withMemoryRebound(to: rusage_info_t?.self, capacity: 1) {
                proc_pid_rusage(getpid(), RUSAGE_INFO_V4, $0)
            }
        }
        var load = 0.0
        getloadavg(&load, 1)
        print(String(
            format: "%7.1f s  %@  (cpu %.1f s, peak %.0f MB, written %.0f MB, load %.0f)", time,
            what, Double(clock()) / Double(CLOCKS_PER_SEC),
            Double(info.ri_lifetime_max_phys_footprint) / 1e6,
            Double(info.ri_diskio_byteswritten) / 1e6, load))
        for (kind, all) in requests.withLock({ $0 }).sorted(by: { $0.key < $1.key }) {
            print(String(
                format: "%19d %@, %.1f MB, last at %.1f s", all.count, kind,
                Double(all.bytes) / 1e6, all.last))
        }
    }
}

/// Prints how long it takes until something is so.
func time(_ what: String, _ isSo: () async throws -> Bool) async throws {
    let start = ContinuousClock.now
    while try await !isSo() { try await Task.sleep(for: .milliseconds(20)) }
    print(String(format: "%7.2f s  %@", start.duration(to: .now) / .seconds(1), what))
}

let storeOptions = LogStore.Options(program: "sync-bench")
func open(_ name: String) throws -> LogStore {
    try LogStore(at: directory.appending(path: name), options: storeOptions)
}

func make() async throws {
    let store = try LogStore.create(at: directory.appending(path: "a"), options: storeOptions)
    let sizes = options["--sizes"]!.map { log($0) }, count = Int(options["--files"]![0])
    var contents: [DataContent] = []
    while contents.count < count {
        let some = try (contents.count..<min(contents.count + 256, count)).map { _ in
            var data = Data(count: Int(exp(.random(in: sizes[0]...sizes[1]))))
            data.withUnsafeMutableBytes { arc4random_buf($0.baseAddress!, $0.count) }
            let writer = try store.blobs.writer(), hash = ContentHash(of: data)
            try writer.write(data)
            contents.append(.content(hash: hash, size: UInt64(data.count), inline: nil))
            return (hash, writer)
        }
        if let error = store.blobs.store(some).values.first { throw error }
    }
    let nodes = Int(options["--nodes"]![0])
    try await store.write(isImport: true) { [contents] change in
        let all = try (0..<nodes).map { _ in try change.createNode() }
        for i in 0..<4 * nodes {
            try change.insertEdge(LogEdge(
                source: all.randomElement()!, label: all[.random(in: 0...nodes / 100)],
                sink: all[i % nodes]))
        }
        for (node, content) in zip(all, contents) { try change.setData(content, of: node) }
    }
}

func sync(_ phase: String) async throws {
    let a = try open("a"), graph = try await a.graphID(), bucket = Bucket()
    // The same in every process, as from a Keychain.
    let keys = GraphKeys(graph: graph, key: GraphKey(bytes: Data(repeating: 1, count: 32))!)
    let setup = SyncSetup(
        remote: SyncRemote(endpoint: "https://bench", bucket: "b", prefix: ""),
        keys: InMemoryGraphKeyStore(keys))
    func start(_ store: LogStore, _ bucket: Bucket) async throws -> SyncEngine {
        let cache = store.directory.appendingPathExtension("cache")
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
        var engine = EngineOptions(cache: cache, deviceName: { "bench" }, program: "sync-bench")
        let uploads = Int(options["--uploads"]![0])
        if uploads > 0 { engine.filesInFlight = uploads }
        let made = SyncEngine(
            store: store, lock: try await .acquire(graph: store.directory), bucket: bucket,
            graph: graph, remote: setup.remote, keys: setup.keys, options: engine)
        Task { await made.run() }
        return made
    }
    switch phase {
    case "upload":
        _ = try await setup.add(a, to: bucket)
        let engine = try await start(a, bucket)
        try await time("everything is sent") {
            let state = try await a.syncState(), unsent = try await a.unsentChanges().count
            return !state.isFirstSyncPending && state.repair == nil && unsent == 0
        }
        bucket.report("in all")
        await engine.stop()
    case "join":
        let b = try await setup.create(
            graph, key: keys.id, at: directory.appending(path: "b"), options: storeOptions)
        _ = try await start(b, bucket)
        try await time("b has all changes") { try await b.historyProgress() == nil }
        bucket.report("can be used")
        let names = try FileManager.default.subpathsOfDirectory(atPath: a.blobs.root.path)
        let files = names.compactMap { ContentHash(hex: String($0.suffix(64))) }
        if let file = files.first(where: { !b.blobs.contains($0) }) {
            try await b.want(file)
            try await time("one file that is wanted") { b.blobs.contains(file) }
        }
        try await b.keepAllFiles(true)
        try await time("all files") { files.allSatisfy(b.blobs.contains) }
        bucket.report("in all")
    default:
        let b = try open("b"), other = Bucket()
        _ = try await start(a, bucket)
        let engine = try await start(b, other)
        // What they do at the start isn't the edit's.
        try await Task.sleep(for: .seconds(8))
        for isOpened in [false, true] {
            for each in [bucket, other] { each.requests.withLock { $0 = [:] } }
            let node = try await a.write { try $0.createNode() }
            try await time("until an edit is sent") { try await a.unsentChanges().count == 0 }
            if isOpened { await engine.wake(.now) }
            try await time("more until b has it" + (isOpened ? ", if its user opens the app" : "")) {
                try await b.nodeExists(node)
            }
            bucket.report("a")
            other.report("b")
        }
    }
}

setvbuf(stdout, nil, _IOLBF, 0)
switch arguments[1] {
case "make": try await make()
case "upload", "join", "edit": try await sync(arguments[1])
default: print(usage)
}
#endif
