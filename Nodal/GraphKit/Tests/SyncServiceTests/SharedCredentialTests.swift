import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore
@testable import GraphSync
@testable import SyncService
import Synchronization
import Testing

/// A bucket that lets in only who has the credentials that are valid now, like a provider.
private final class GuardedBucket: Sendable {
    let objects = InMemoryObjectStore()
    let valid: Mutex<S3Credentials?>
    let refusals = Mutex(0)
    static let refusal = ObjectStoreError.http(
        status: 403, code: "InvalidAccessKeyId", message: nil, request: "GET b")

    init(_ valid: S3Credentials?) { self.valid = Mutex(valid) }

    func open(_ remote: RemoteOptions, _ credentials: () throws -> S3Credentials) throws
        -> any ObjectStore { Door(bucket: self, credentials: try credentials()) }

    private struct Door: ObjectStore {
        let bucket: GuardedBucket
        let credentials: S3Credentials

        private func enter() throws -> InMemoryObjectStore {
            if bucket.valid.withLock({ $0 }) == credentials { return bucket.objects }
            bucket.refusals.withLock { $0 += 1 }
            throw GuardedBucket.refusal
        }

        func put(
            _ key: String, _ content: ObjectContent, if condition: WriteCondition,
            onProgress: @escaping @Sendable (Int64) -> Void
        ) async throws -> WriteResult {
            try await enter().put(key, content, if: condition, onProgress: onProgress)
        }
        func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
            try await enter().get(key, unless: known, limit: limit)
        }
        func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
            try await enter().get(key, range: range, of: etag)
        }
        func head(_ key: String) async throws -> ObjectInfo? { try await enter().head(key) }
        func delete(_ key: String) async throws { try await enter().delete(key) }
        func list(
            prefix: String, delimiter: String?, startAfter: String?,
            continuationToken: String?, maxKeys: Int?
        ) async throws -> ListPage {
            try await enter().list(
                prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: continuationToken, maxKeys: maxKeys)
        }
    }
}

/// One credential for each bucket, which iCloud Keychain brings to every device of an Apple Account
/// (docs/storage-sync-next/commands-and-configuration.md, Credentials). Here a fake Keychain gets
/// the items, as nothing else tells the programs.
@Suite struct SharedCredentialTests {
    private let one = S3Credentials(accessKeyID: "ONE", secretAccessKey: "first-secret")
    private let two = S3Credentials(accessKeyID: "TWO", secretAccessKey: "second-secret")
    private let id = BucketID(endpoint: "https://e.example", bucket: "b")

    private func words(prefix: String) -> [String] {
        ["--endpoint", id.endpoint, "--bucket", id.bucket, "--prefix", prefix]
    }

    /// What iCloud Keychain does.
    private func deliver(_ credentials: S3Credentials, to keychain: FakeKeychain) {
        keychain.state.withLock {
            $0.items[.init(id)] = .init(
                data: Data(credentials.secretAccessKey.utf8),
                generic: Data(credentials.accessKeyID.utf8))
        }
    }

    /// A Mac with a Keychain of its own, or with one that another Mac shares with it.
    private func mac(
        _ bucket: GuardedBucket, _ keychain: FakeKeychain, like other: Mac? = nil,
        adjust: @escaping @Sendable (inout ServiceContext) -> Void = { _ in }
    ) -> Mac {
        Mac(bucketOf: other) {
            $0.credentials = KeychainCredentialStore(keychain: keychain)
            $0.bucket = { try bucket.open($0, $1) }
            adjust(&$0)
        }
    }

    // MARK: Engines

    /// Its engine waits as long as others, but the time goes faster.
    private func macThatHearsNothing(_ bucket: GuardedBucket, _ keychain: FakeKeychain) -> Mac {
        let start = ContinuousClock.now, speed = 100
        return mac(bucket, keychain) {
            $0.notifications = { AsyncStream(Void.self, { _ in }) }
            $0.fileChanges = { _ in AsyncStream(Void.self, { _ in }) }
            $0.sleep = { try await Task.sleep(for: $0 / speed) }
            $0.adjustEngine = {
                $0.now = { start + (ContinuousClock.now - start) * speed }
                $0.sleep = { try await Task.sleep(for: $0 / speed) }
            }
        }
    }

    /// The service hears of nothing, and nobody runs a command. It has no credentials at first. Later
    /// the bucket refuses those that it has, until others arrive.
    @Test func engineTakesWhatArrives() async throws {
        let bucket = GuardedBucket(one), keychain = FakeKeychain()
        let mac = macThatHearsNothing(bucket, keychain)
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + words(prefix: "p")).status == 0)
        try await mac.whileServing {
            try await eventually { mac.log.contains("(no-credentials)") }
            deliver(one, to: keychain)
            try await eventually { try await store.unsentChanges().count == 0 }

            bucket.valid.withLock { $0 = two }
            try await store.write { _ = try $0.createNode() }
            try await eventually {
                try await store.syncState().lastErrors.contains { $0.contains("InvalidAccessKeyId") }
            }
            // It goes on trying, with what is stored at that moment.
            let refusals = bucket.refusals.withLock { $0 }
            try await eventually { bucket.refusals.withLock { $0 } > refusals + 2 }
            #expect(try await store.unsentChanges().count == 1)
            deliver(two, to: keychain)
            try await eventually {
                let state = try await store.syncState()
                return try await store.unsentChanges().count == 0 && state.lastErrors.isEmpty
            }
        }
        // One engine did all of it.
        #expect(mac.log.components(separatedBy: "Syncing \(mac.path("g"))\n").count == 2)
        for text in [mac.log, try await mac.run(["status"]).text] {
            #expect(!text.contains("secret"), "\(text)")
        }
    }

    /// Whoever asks for a look hears of the refusal, until other credentials are here.
    @Test func aLookTakesWhatArrives() async throws {
        let bucket = GuardedBucket(one), keychain = FakeKeychain()
        let mac = macThatHearsNothing(bucket, keychain)
        deliver(one, to: keychain)
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + words(prefix: "p")).status == 0)
        func problemAndLine() async throws -> (problem: SyncProblem?, line: String) {
            let state = try await GraphSyncState(of: store, mac.configuration.load())
            let problems = state.problems(of: store.directory, advice: .ge)
            return (GraphSyncState.first(of: problems), state.line(problems))
        }
        try await mac.whileServing {
            try await eventually { try await problemAndLine().line.hasPrefix("Up to date") }

            bucket.valid.withLock { $0 = two }
            try await store.write { _ = try $0.createNode() }
            let refused = try await mac.run(["now", "g"])
            #expect(refused.status == 1 && refused.text.contains("InvalidAccessKeyId"), "\(refused.text)")
            // The rest of that pass comes after the answer.
            try await eventually {
                let (problem, line) = try await problemAndLine()
                return problem?.kind == .repair && line.hasPrefix("Syncing failed")
                    && line.contains("1 unsynced change")
            }

            deliver(two, to: keychain)
            let accepted = try await mac.run(["now", "g"])
            #expect(accepted.status == 0, "\(accepted.text)")
            try await eventually {
                let (problem, line) = try await problemAndLine()
                return problem == nil && line.hasPrefix("Up to date")
            }
        }
    }

    /// Requests that are under way at once all go on, and the Keychain is read only once the bucket
    /// has refused one. From then on, it is read before the next try too.
    @Test func asksAgainWithOtherCredentials() async throws {
        let guarded = GuardedBucket(one), reads = Mutex(0), stored = Mutex<S3Credentials?>(one)
        struct Locked: Error {}
        let isLocked = Mutex(false)
        let bucket = EngineBucket(
            try guarded.open(.init(endpoint: "https://e", bucket: "b", prefix: ""), { one }), one,
            stored: {
                reads.withLock { $0 += 1 }
                if isLocked.withLock({ $0 }) { throw Locked() }
                return stored.withLock { $0 }
            },
            open: { new in
                try guarded.open(.init(endpoint: "https://e", bucket: "b", prefix: ""), { new })
            })
        try await bucket.put("x", .data(Data([1])))
        await guarded.objects.inject(.init(.get, error: ObjectStoreError.transport(
            code: -1009, description: "offline", request: "GET x")))
        await #expect(throws: ObjectStoreError.self) { try await bucket.get("x") }
        #expect(reads.withLock { $0 } == 0)

        guarded.valid.withLock { $0 = two }
        await #expect(throws: GuardedBucket.refusal) { try await bucket.get("x") }
        #expect(reads.withLock { $0 } == 1)
        // None are there, or they can't be read.
        stored.withLock { $0 = nil }
        await #expect(throws: GuardedBucket.refusal) { try await bucket.get("x") }
        isLocked.withLock { $0 = true }
        await #expect(throws: GuardedBucket.refusal) { try await bucket.get("x") }
        isLocked.withLock { $0 = false }

        #expect(reads.withLock { $0 } == 5)

        func put(_ prefix: String) async throws {
            try await withThrowingTaskGroup(of: Void.self) { group in
                for i in 1...20 {
                    group.addTask { try await bucket.put("\(prefix)\(i)", .data(Data([2]))) }
                }
                try await group.waitForAll()
            }
        }
        stored.withLock { $0 = two }
        try await put("y")
        #expect(reads.withLock { $0 } == 6)
        // Nothing went out with the old ones any more.
        #expect(guarded.refusals.withLock { $0 } == 3)
        guarded.valid.withLock { $0 = one }
        stored.withLock { $0 = one }
        try await put("z")
        #expect(try await bucket.listAll(prefix: "").objects.count == 41)
        #expect(reads.withLock { $0 } == 7)
    }

    // MARK: Joining

    /// The other device has the key and the credentials from iCloud Keychain.
    @Test func joinsWithNothingTyped() async throws {
        let bucket = GuardedBucket(one), keychain = FakeKeychain()
        let mac = mac(bucket, keychain), other = self.mac(bucket, keychain, like: mac)
        let nothing = try await other.run(["join", "new"])
        #expect(nothing.status == 1 && nothing.text.contains("(needs-remote)"))
        deliver(one, to: keychain)
        let none = try await other.run(["join", "new"])
        #expect(none.status == 1 && none.text.contains("(which-graph)"))
        #expect(!FileManager.default.fileExists(atPath: other.path("new")))

        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + words(prefix: "main")).status == 0)
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        let graph = try await store.graphID()
        #expect(try other.context.knownBuckets()
            == [RemoteOptions(endpoint: id.endpoint, bucket: id.bucket, prefix: "")])
        try await other.whileServing {
            let joined = try await other.run(["join", "new"])
            #expect(joined.status == 0, "\(joined.text)")
            #expect(joined.text.hasSuffix("Read the history. \(other.path("new")) is complete\n"))
        }
        let copy = try other.store("new")
        #expect(try await copy.nodes() == store.nodes())
        #expect(try await copy.syncState().place
            == GraphPlace(graph, SyncRemote(endpoint: id.endpoint, bucket: id.bucket, prefix: "main")))
    }

    /// Nothing is chosen for the user, who can take one of the commands.
    @Test func saysWhichGraphsThereAre() async throws {
        let bucket = GuardedBucket(one), keychain = FakeKeychain()
        deliver(one, to: keychain)
        let mac = mac(bucket, keychain), graphs = [GraphID.random(), .random(), .random()]
        for (graph, prefix) in zip(graphs, ["", "main/", "a/b/"]) {
            try await bucket.objects.put("\(prefix)\(graph.hex)/devices/v1/directory", .data(Data([1])))
        }
        try await bucket.objects.put("/x", .data(Data([1])))
        let remote = RemoteOptions(endpoint: id.endpoint, bucket: id.bucket, prefix: "")
        var main = remote
        main.prefix = "main"
        #expect(try await GraphJoin(from: remote, mac.context).graphsAndBelow()
            == [FoundGraph(graphs[0], at: remote), FoundGraph(graphs[1], at: main)])
        let several = try await mac.run(["join", "new"])
        #expect(several.status == 1 && several.text.contains("(which-graph)"))
        #expect(several.text.contains(
            "ge sync join \(mac.path("new")) \(graphs[1].hex) \(main.arguments)"), "\(several.text)")
        // One that the listing doesn't show has to be named with its place.
        #expect(try await mac.run(["join", "new", graphs[2].hex]).text.contains("(which-graph)"))
        #expect(try await mac.run(["join", "new", graphs[1].hex]).text.contains("(invalid-directory)"))
    }

    /// What a bucket has that can't be asked, nobody knows.
    @Test func joinsNothingIfABucketCannotBeAsked() async throws {
        let open = InMemoryObjectStore(), closed = GuardedBucket(nil), graph = GraphID.random()
        let mac = Mac {
            $0.bucket = { $0.bucket == "open" ? open : try closed.open($0, $1) }
        }
        for bucket in ["closed", "open"] {
            mac.credentials.save(one, for: BucketID(endpoint: id.endpoint, bucket: bucket))
        }
        let empty = try await mac.run(["join", "new"])
        #expect(empty.status == 1 && empty.text.contains("The other buckets"), "\(empty.text)")
        try await open.put("p/\(graph.hex)/devices/v1/directory", .data(Data([1])))
        let place = RemoteOptions(endpoint: id.endpoint, bucket: "open", prefix: "p")
        for words in [[], [graph.hex]] {
            let one = try await mac.run(["join", "new"] + words)
            #expect(one.status == 1 && one.text.contains("(which-graph)"))
            #expect(one.text.contains("\(id.endpoint) bucket closed: "), "\(one.text)")
            #expect(one.text.contains("InvalidAccessKeyId"))
            #expect(one.text.contains(
                "ge sync join \(mac.path("new")) \(graph.hex) \(place.arguments)"), "\(one.text)")
        }
        #expect(!FileManager.default.fileExists(atPath: mac.path("new")))
        // The answer is about the place that was given.
        let given = try await mac.run(
            ["join", "new", "--endpoint", id.endpoint, "--bucket", "open", "--prefix", "other"])
        #expect(given.status == 1 && given.text.contains("bucket open prefix other"), "\(given.text)")
        #expect(!given.text.contains("on this Mac"))
    }

    /// The item doesn't say in which region a bucket is.
    @Test func regionOfAKnownBucket() throws {
        let mac = Mac()
        let amazon = BucketID(endpoint: "https://S3.eu-west-1.amazonaws.com", bucket: "b")
        for bucket in [amazon, id] { mac.credentials.save(one, for: bucket) }
        #expect(try mac.context.knownBuckets().map(\.region) == ["eu-west-1", "auto"])
        try mac.configuration.change {
            $0.set(GraphConfiguration(
                directory: mac.path("g"),
                ConfiguredGraph(testGraph, remote: RemoteOptions(
                    endpoint: id.endpoint, bucket: id.bucket, prefix: "p", region: "r"))))
        }
        #expect(try mac.context.knownBuckets().map(\.region) == ["eu-west-1", "r"])
    }

    // MARK: Entering

    /// The bucket checks what is stored, and some buckets refuse requests that name another region.
    @Test func triesCredentialsWithTheRegion() async throws {
        let regions = Mutex<[String]>([]), bucket = InMemoryObjectStore()
        let mac = Mac {
            $0.bucket = { remote, _ in
                regions.withLock { $0.append(remote.region) }
                return bucket
            }
        }
        func store(_ endpoint: String, _ words: [String] = []) async throws {
            let command = ["set-credentials", "--access-key-id", "ONE", "--endpoint", endpoint]
            #expect(try await mac.run(command + ["--bucket", "b"] + words, answers: ["s"]).status == 0)
        }
        try await store("https://S3.eu-west-1.amazonaws.com")
        try await store("https://s3.eu-west-1.amazonaws.com", ["--region", "given"])
        try await store(id.endpoint)
        try mac.configuration.change {
            $0.set(GraphConfiguration(
                directory: mac.path("g"),
                ConfiguredGraph(testGraph, remote: RemoteOptions(
                    endpoint: id.endpoint, bucket: id.bucket, prefix: "p", region: "configured"))))
        }
        try await store(id.endpoint)
        #expect(regions.withLock { $0 } == ["eu-west-1", "given", "auto", "configured"])
    }

    /// A mistyped one would reach every device.
    @Test func commandStoresOnlyAcceptedCredentials() async throws {
        let bucket = GuardedBucket(one), keychain = FakeKeychain(), mac = mac(bucket, keychain)
        let command = ["set-credentials", "--access-key-id"], place = Array(words(prefix: "").prefix(4))
        for _ in 1...2 {
            let refused = try await mac.run(command + ["TWO"] + place, answers: ["second-secret"])
            #expect(refused.status == 1 && refused.text.contains("(credentials-not-accepted)"))
            #expect(!refused.text.contains("secret"))
            #expect(try KeychainCredentialStore(keychain: keychain).load(for: id)
                == (keychain.state.withLock { $0.items.isEmpty } ? nil : one))
            let stored = try await mac.run(command + ["ONE"] + place, answers: ["first-secret"])
            #expect(stored.status == 0, "\(stored.text)")
            #expect(try KeychainCredentialStore(keychain: keychain).load(for: id) == one)
        }
    }
}
