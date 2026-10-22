import Foundation
import GraphStore
@testable import GraphSync
import Testing

@Suite struct FileSystemObjectStoreTests {
    func makeStore(pageSize: Int = 1000) -> FileSystemObjectStore {
        FileSystemObjectStore(
            endpoint: temporaryGraphDirectory("remote"), bucket: "bucket", pageSize: pageSize)!
    }

    @Test func listingSemanticsMatchTheInMemoryStore() async throws {
        let keys = ["p/a/1", "p/a/2", "p/b/1", "p/c", "p/d/x/y", "q/z", "p/a", ".hidden/k"]
        let files = makeStore(pageSize: 2)
        let memory = InMemoryObjectStore(pageSize: 2)
        for key in keys.shuffled() {
            try await files.put(key, data: Data(key.utf8))
            try await memory.put(key, data: Data(key.utf8))
        }
        for prefix in ["", "p/", "p/a", "q/", "r/", ".hidden/"] {
            for delimiter in [nil, "/"] {
                for startAfter in [nil, "p/a", "p/a/2", "p/b/", "p/c", "z"] {
                    let a = try await files.listAll(
                        prefix: prefix, delimiter: delimiter, startAfter: startAfter)
                    let b = try await memory.listAll(
                        prefix: prefix, delimiter: delimiter, startAfter: startAfter)
                    #expect(a.objects == b.objects, "\(prefix) \(String(describing: delimiter))")
                    #expect(a.commonPrefixes == b.commonPrefixes)
                }
            }
        }
        let delimited = try await files.listAll(prefix: "p/", delimiter: "/")
        #expect(delimited.commonPrefixes == ["p/a/", "p/b/", "p/d/"])
        #expect(delimited.objects.map(\.key) == ["p/a", "p/c"])
        let first = try await files.list(
            prefix: "p/", delimiter: nil, startAfter: nil, continuationToken: nil, maxKeys: nil)
        #expect(first.objects.map(\.key) == ["p/a", "p/a/1"])
        let second = try await files.list(
            prefix: "p/", delimiter: nil, startAfter: nil,
            continuationToken: first.nextContinuationToken, maxKeys: 1)
        #expect(second.objects.map(\.key) == ["p/a/2"])
    }

    @Test func objects() async throws {
        let store = makeStore()
        #expect(try await store.head("k") == nil)
        await #expect(throws: ObjectStoreError.notFound(key: "k")) {
            _ = try await store.get("k")
        }
        // Listing a bucket that was never written is empty.
        #expect(try await store.listAll(prefix: "").objects.isEmpty)
        try await store.put("k", data: Data("one".utf8))
        try await store.put("k", data: Data("three".utf8))
        #expect(try await store.get("k") == Data("three".utf8))
        #expect(try await store.head("k") == ObjectInfo(key: "k", size: 5))
        try await store.put("odd %2F key/ü", data: Data())
        #expect(try await store.listAll(prefix: "odd").objects
            == [ObjectInfo(key: "odd %2F key/ü", size: 0)])
        try await store.delete("k")
        try await store.delete("k")
        #expect(try await store.head("k") == nil)
        // No temporary files are left behind or listed.
        let names = try FileManager.default.contentsOfDirectory(atPath: store.directory.path)
        #expect(names.count == 1)
    }

    @Test func endpoints() {
        let store = FileSystemObjectStore(endpoint: URL(string: "file:///tmp/r")!, bucket: "b")
        #expect(store?.directory.path == "/tmp/r/b")
        #expect(FileSystemObjectStore(
            endpoint: URL(string: "https://example.com")!, bucket: "b") == nil)
    }

    @Test func enginesSyncThroughADirectory() async throws {
        let remoteRoot = temporaryGraphDirectory("remote")
        let graph = GraphID.random()
        var engines: [SyncEngine] = []
        for i in 0..<2 {
            let store = try await GraphStore.create(
                at: temporaryGraphDirectory("device\(i)"), mode: .synced, graphID: graph)
            let remote = FileSystemObjectStore(endpoint: remoteRoot, bucket: "b", pageSize: 1)!
            let lock = try #require(try await EngineLock.tryAcquire(graph: store.directory))
            engines.append(SyncEngine(
                store: store, remote: remote, prefix: "graphs", lock: lock, clock: ManualClock()))
        }
        let (a, b) = (engines[0], engines[1])
        try await a.store.insertEdge(edge("x", "l", "y"))
        try await a.store.setData(Data("payload".utf8), for: nid("x"))
        try await a.flush()
        try await b.store.insertEdge(edge("y", "l", "z"))
        try await b.flush()
        for engine in [a, b] {
            await engine.trigger()
            await engine.runDueWork()
        }
        #expect(try await a.store.materializedSnapshot() == b.store.materializedSnapshot())
        let hash = try #require(try await b.store.data(of: nid("x"))?.hash)
        try await b.store.want(hash)
        await b.runDueWorkAndBlobTransfers()
        #expect(try b.store.blobs.read(hash, verify: true) == Data("payload".utf8))
    }
}
