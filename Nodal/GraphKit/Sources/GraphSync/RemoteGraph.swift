import Foundation
import GraphEncryption
import GraphStore

/// A graph in a bucket: its objects by name, sealed and opened with its key.
public struct RemoteGraph: Sendable {
    public let store: any ObjectStore
    public let keys: GraphKeys
    /// Where the graph's objects are: `<prefix>/<graph id hex>/`.
    public let root: String
    var retries: RetryPolicy
    /// Called when a part of a segment or file has gone up, and when a complete listing gets on.
    let onProgress: @Sendable () -> Void

    /// - Parameter prefix: as configured, without a leading or trailing
    ///   slash; may be empty.
    public init(
        store: any ObjectStore, prefix: String, keys: GraphKeys,
        retries: RetryPolicy = .standard,
        onProgress: @escaping @Sendable () -> Void = {}
    ) {
        self.store = store
        self.keys = keys
        self.retries = retries
        self.onProgress = onProgress
        root = Self.root(of: keys.graph, prefix: prefix)
    }

    static func root(of graph: GraphID, prefix: String) -> String {
        (prefix.isEmpty ? "" : prefix + "/") + graph.hex + "/"
    }

    public var graph: GraphID { keys.graph }

    public func key(_ name: ObjectName) -> String { root + name.path }

    // MARK: Statuses and the directory

    /// A status or the directory as it was read.
    public struct Version<Record: Sendable & Equatable>: Sendable, Equatable {
        public var content: RecordContent<Record>
        public var etag: ETag
        public var lastModified: Date
    }

    public enum RecordReading<Record: Sendable & Equatable>: Sendable, Equatable {
        case found(Version<Record>)
        /// It is still the version that the reader has.
        case unchanged
        case absent
    }

    public func status(
        of device: DeviceID, unless known: ETag? = nil
    ) async throws -> RecordReading<DeviceStatus> {
        try await read(.status(device), unless: known) {
            DeviceStatus.read($0, graph: graph, device: device)
        }
    }

    /// Throws `WrongGraphKey` if it is sealed with another key.
    public func directory(
        unless known: ETag? = nil
    ) async throws -> RecordReading<DeviceDirectory> {
        try await read(.directory, unless: known) { DeviceDirectory.read($0, graph: graph) }
    }

    /// Junk may be damage from transit, so it is fetched a second time, and
    /// counts as junk only if that is junk too. The same goes for a directory
    /// that names another key.
    private func read<Record>(
        _ name: ObjectName, unless known: ETag?, _ parse: (Data) -> RecordContent<Record>
    ) async throws -> RecordReading<Record> {
        do {
            let first = try await readOnce(name, unless: known, parse)
            guard case .found(let version) = first, case .junk = version.content else {
                return first
            }
        } catch is WrongGraphKey {}
        try await retries.pause(1)
        return try await readOnce(name, unless: known, parse)
    }

    /// A longer status or directory is junk (**permanent**), so none is written.
    static let recordLimit: Int64 = 1_024 * 1_024

    private func readOnce<Record>(
        _ name: ObjectName, unless known: ETag?, _ parse: (Data) -> RecordContent<Record>
    ) async throws -> RecordReading<Record> {
        switch try await store.get(key(name), unless: known, limit: Self.recordLimit) {
        case .absent: return .absent
        case .unchanged: return .unchanged
        case .tooLarge(let info):
            return .found(Version(
                content: .junk(reason: "It is larger than 1 MiB (\(info.size) bytes)"),
                etag: info.etag, lastModified: info.lastModified))
        case .object(let object):
            let content: RecordContent<Record>
            do {
                content = parse(try keys.open(object.data, as: name))
            } catch JunkObject.otherKey(let found) where name == .directory {
                throw WrongGraphKey(object: key(name), found: found, expected: keys.id)
            } catch let junk as JunkObject {
                content = .junk(reason: junk.description)
            }
            return .found(Version(
                content: content, etag: object.etag, lastModified: object.lastModified))
        }
    }

    /// The answer to a write of a status or of the directory.
    public enum RecordWrite: Sendable, Equatable {
        case written(ETag)
        /// The object is no longer the version that the write was based on.
        /// Read it again, and decide by what it holds: that can be this very
        /// write, if its answer was lost.
        case changed
    }

    /// Writes a status in place of the version `base`, or where there is none
    /// (nil).
    /// - Parameter begin: called right before each attempt. If it throws, nothing more is
    ///   written.
    public func write(
        _ status: DeviceStatus, over base: ETag?, begin: @Sendable () async throws -> Void = {}
    ) async throws -> RecordWrite {
        try await write(status.encoded(), as: .status(status.device), over: base, begin: begin)
    }

    /// Writes the directory in place of the version `base`, or where there is
    /// none (nil).
    public func write(
        _ directory: DeviceDirectory, over base: ETag?
    ) async throws -> RecordWrite {
        try await write(directory.encoded(), as: .directory, over: base)
    }

    /// After a failure that doesn't say whether the write took effect, backs
    /// off and looks at the object again. The same write is sent again only
    /// while the object is still `base`, and its condition then makes sure
    /// that at most one of them takes effect. If it throws an error that
    /// `mayHaveWritten`, the outcome is unclear, and otherwise nothing was written.
    private func write(
        _ content: Data, as name: ObjectName, over base: ETag?,
        begin: @Sendable () async throws -> Void = {}
    ) async throws -> RecordWrite {
        let key = key(name)
        let envelope = try keys.seal(content, as: name)
        guard envelope.count <= Self.recordLimit else {
            throw ObjectTooLarge(name: name, size: envelope.count)
        }
        var attempt = 0
        // From then on, no later failure says that nothing was written.
        var unclear: ObjectStoreError?
        while true {
            try await begin()
            do {
                switch try await store.put(
                    key, .data(envelope), if: base.map(WriteCondition.unchanged) ?? .absent)
                {
                case .written(let etag): return .written(etag)
                case .refused: return .changed
                }
            } catch let error as ObjectStoreError {
                guard error.mayHaveWritten else { throw unclear ?? error }
                unclear = error
                while true {
                    attempt += 1
                    guard attempt < retries.attempts else { throw error }
                    try await retries.pause(attempt)
                    do {
                        guard try await store.head(key)?.etag == base else { return .changed }
                        break
                    } catch let later as ObjectStoreError {
                        guard later.mayHaveWritten else { throw error }
                    }
                }
            }
        }
    }

    // MARK: Completing the directory

    /// Makes sure that the directory lists `devices`. If it is missing or junk,
    /// also every device that has a status. Call it only when the first-sync
    /// gate has cleared, and with a key that is known to be the graph's. One
    /// that is sealed with another key is never written over.
    ///
    /// - Returns: the devices that it lists now.
    @discardableResult
    public func addToDirectory(
        _ devices: Set<DeviceID>
    ) async throws -> Set<DeviceID> {
        var wanted = devices
        var hasListed = false
        var attempt = 0
        while true {
            var directory = DeviceDirectory(graph: graph, devices: [])
            var base: ETag?
            var mustList = false
            var isJunk = false
            switch try await self.directory() {
            case .found(let version):
                base = version.etag
                switch version.content {
                case .valid(let found): directory = found
                case .junk: (isJunk, mustList) = (true, true)
                case .newerVersion(let number): throw NewerRemoteFormat.directory(number)
                }
            case .absent: mustList = true
            case .unchanged: preconditionFailure("read without a known version")
            }
            if mustList && !hasListed {
                wanted.formUnion(try await devicesWithStatus().0)
                hasListed = true
            }
            if !isJunk, directory.devices.isSuperset(of: wanted) {
                return directory.devices
            }
            directory.devices.formUnion(wanted)
            // Refused or lost: whoever wrote it meanwhile may have added other
            // devices, so begin again from what it holds now.
            if case .written = try await write(directory, over: base) {
                return directory.devices
            }
            attempt += 1
            guard attempt < retries.attempts else { throw DirectoryHasChanged() }
            try await retries.pause(attempt)
        }
    }

    /// Every device id that has a status, by listing them, and the names there
    /// that are neither one nor the directory's.
    func devicesWithStatus() async throws -> (Set<DeviceID>, otherNames: [String]) {
        var devices: Set<DeviceID> = []
        var otherNames: [String] = []
        for object in try await store.listAll(prefix: root + "devices/v1/").objects {
            let path = String(object.key.dropFirst(root.count))
            switch ObjectName(path: path) {
            case .status(let device): devices.insert(device)
            case .directory: break
            default: otherNames.append(path)
            }
        }
        return (devices, otherNames)
    }
}

/// How often a request with an unclear outcome is repeated, and how long the
/// engine waits before that.
public struct RetryPolicy: Sendable {
    public var attempts: Int
    /// Waits before the repetition with this number, from 1.
    public var pause: @Sendable (Int) async throws -> Void

    public init(attempts: Int, pause: @escaping @Sendable (Int) async throws -> Void) {
        self.attempts = attempts
        self.pause = pause
    }

    /// 1, 2, 4 and 8 seconds, each up to half longer, so that devices that
    /// failed together don't try again together. R2 refuses writes of one
    /// object that come more often than about once a second.
    public static let standard = RetryPolicy(attempts: 5) { attempt in
        try await Task.sleep(for: .seconds(Double(1 << (attempt - 1)) * .random(in: 1...1.5)))
    }
}

/// The directory is sealed with another key than the graph's. A graph never has
/// two keys unless something went wrong, and the directory is the evidence. So
/// it stays, and nothing is synced until a person has decided.
public struct WrongGraphKey: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// The directory's whole key in the bucket.
    public var object: String
    public var found: KeyID
    public var expected: KeyID

    public var description: String {
        "The list of the graph's devices in the bucket was encrypted with the key \(found.hex), but "
            + "this device has the key \(expected.hex) for the graph, so it doesn't sync. If you "
            + "have the other key, you can merge into the graph that is there, with ge sync join "
            + "--merge. Otherwise, if no other device syncs with this bucket and you need nothing that "
            + "is in it, delete the object \(object) (wrong-graph-key)"
    }

    public var errorDescription: String? { description }
}

/// Readers would take what was to be written for junk.
struct ObjectTooLarge: Error, Equatable, CustomStringConvertible {
    let name: ObjectName
    let size: Int

    var description: String {
        let what = name == .directory
            ? "The list of the graph's devices" : "The status of a device of this graph"
        return "\(what) takes \(size) bytes, and other devices read at most 1 MiB of it. So it "
            + "wasn't uploaded, and the bucket keeps the old one (object-too-large)"
    }
}

/// Others wrote the directory again and again while this device added to it.
struct DirectoryHasChanged: Error, CustomStringConvertible {
    var description: String {
        "The bucket keeps refusing to replace the list of the graph's devices, as if others were "
            + "changing it all the time. The engine tries again later (directory-changed)"
    }
}

/// Part of the remote was written by a newer program, in a format that this
/// one doesn't know.
public enum NewerRemoteFormat: Error, Equatable, CustomStringConvertible, LocalizedError {
    case directory(UInt64)
    /// This device's own status.
    case status(UInt64)

    public var description: String {
        switch self {
        case .directory(let version):
            "A newer version of the program changed the synced graph's list of devices "
                + "(format \(version)). Update this program to go on syncing (upgrade-needed)"
        case .status(let version):
            "A newer version of the program wrote this device's status (format \(version)). "
                + "Update this program to go on syncing (upgrade-needed)"
        }
    }

    public var errorDescription: String? { description }
}
