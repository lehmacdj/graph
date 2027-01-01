import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore
import Testing
@testable import GraphSync

/// A status or the directory of more than 1 MiB is junk
/// (docs/storage-sync/encryption.md, Opening an envelope).
@Suite struct RecordSizeTests {
    static let limit = 1_048_576
    let graph = GraphID(uncheckedBytes: Data(repeating: 7, count: 16))
    let device = DeviceID(uncheckedBytes: Data(repeating: 1, count: 16))
    let bucket = InMemoryObjectStore()
    let retries = RetryPolicy(attempts: 2) { _ in }
    var keys: GraphKeys {
        GraphKeys(graph: graph, key: GraphKey(bytes: Data(repeating: 1, count: 32))!)
    }
    var remote: RemoteGraph {
        RemoteGraph(store: bucket, prefix: "p", keys: keys, retries: retries)
    }

    /// A status whose name makes its envelope the largest within the limit, or
    /// the next larger one that the padding allows.
    func status(isTooLarge: Bool) throws -> (status: DeviceStatus, sealed: Data) {
        // Padded lengths of this size are multiples of 16 KiB.
        let padded = Self.limit - (isTooLarge ? 0 : 16_384)
        var status = DeviceStatus(
            graph: graph, device: device, count: 0, lastIDs: [], name: "", program: "test")
        // 8 bytes of framing, and 4 more in the head of a long name
        status.name = String(repeating: "n", count: padded - 8 - 4 - status.encoded().count)
        let sealed = try keys.seal(status.encoded(), as: .status(device))
        #expect(sealed.count == padded + 53 + 16 * 16)
        #expect((sealed.count > Self.limit) == isTooLarge)
        return (status, sealed)
    }

    @Test func statuses() async throws {
        for isTooLarge in [false, true] {
            let (status, sealed) = try status(isTooLarge: isTooLarge)
            try await bucket.put(remote.key(.status(device)), .data(sealed))
            guard case .found(let version) = try await remote.status(of: device) else {
                Issue.record("the status wasn't found")
                return
            }
            #expect(version.content == (isTooLarge
                ? .junk(reason: "It is larger than 1 MiB (\(sealed.count) bytes)")
                : .valid(status)))
        }
    }

    /// Nothing is written that readers would take for junk, and what is there stays.
    @Test func writes() async throws {
        let (fits, sealed) = try status(isTooLarge: false)
        guard case .written(let etag) = try await remote.write(fits, over: nil) else {
            Issue.record("the status wasn't written")
            return
        }
        let (status, tooLong) = try status(isTooLarge: true)
        let error = ObjectTooLarge(name: .status(device), size: tooLong.count)
        await #expect(throws: error) { _ = try await remote.write(status, over: etag) }
        #expect(error.description.hasSuffix("(object-too-large)"))
        let key = remote.key(.status(device))
        #expect(try await bucket.head(key)?.etag == etag)
        #expect(try await bucket.head(key)?.size == Int64(sealed.count))

        let devices = Set((0..<65_000).map { number in
            DeviceID(uncheckedBytes: ContentHash(of: Data("\(number)".utf8)).bytes.prefix(16))
        })
        func write(_ devices: Set<DeviceID>, over base: ETag?) async throws -> ETag? {
            let directory = DeviceDirectory(graph: graph, devices: devices)
            guard case .written(let etag) = try await remote.write(directory, over: base)
            else { return nil }
            return etag
        }
        await #expect(throws: ObjectTooLarge.self) { _ = try await write(devices, over: nil) }
        #expect(try await bucket.head(remote.key(.directory)) == nil)
        let small = try #require(try await write([device], over: nil))
        await #expect(throws: ObjectTooLarge.self) { _ = try await write(devices, over: small) }
        #expect(try await bucket.head(remote.key(.directory))?.etag == small)
    }

    /// No envelope is exactly as long as the limit, so these aren't any: only
    /// the longer one isn't opened to find that out.
    @Test func theLimitIsExact() async throws {
        for (length, isTooLarge) in [(Self.limit, false), (Self.limit + 1, true)] {
            try await bucket.put(remote.key(.directory), .data(Data(count: length)))
            guard case .found(let version) = try await remote.directory(),
                case .junk(let reason) = version.content
            else {
                Issue.record("junk was accepted")
                return
            }
            #expect(reason.contains("larger than 1 MiB") == isTooLarge)
            // and for a device that joins
            let setup = SyncSetup(
                remote: SyncRemote(
                    endpoint: "https://bucket.example", bucket: "b", prefix: "p"),
                keys: InMemoryGraphKeyStore(keys), retries: retries)
            let error = await #expect(throws: SyncSetupError.self) {
                try await setup.find(graph, in: bucket)
            }
            #expect("\(try #require(error))".contains("larger than 1 MiB") == isTooLarge)
        }
    }

    /// The key is found with an object that opens, but not with one that is too
    /// large.
    @Test func findingTheKey() async throws {
        for isTooLarge in [false, true] {
            let sealed = try status(isTooLarge: isTooLarge).sealed
            try await bucket.put(remote.key(.status(device)), .data(sealed))
            let directory = FileManager.default.temporaryDirectory
                .appending(path: "RecordSizeTests-\(UUID().uuidString)")
            defer { try? FileManager.default.removeItem(at: directory) }
            let finder = KeyFinder(
                store: try LogStore.create(
                    at: directory, mode: .synced, graph: graph, options: .test),
                keyStore: InMemoryGraphKeyStore(keys), bucket: bucket, prefix: "p",
                retries: retries)
            if isTooLarge {
                await #expect(throws: KeyProblem.nothingOpens) { try await finder.find() }
            } else {
                #expect(try await finder.find().id == keys.id)
            }
        }
    }
}
