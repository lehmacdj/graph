import Foundation
import GraphEncryption
import GraphStore

/// A graph in a bucket: its objects by name, sealed and opened with its key.
public struct RemoteGraph: Sendable {
    public let store: any ObjectStore
    public let keys: GraphKeys
    /// Where the graph's objects are: `<prefix>/<graph id hex>/`.
    public let root: String
    let retries: RetryPolicy

    /// - Parameter prefix: as configured, without a leading or trailing
    ///   slash; may be empty.
    public init(
        store: any ObjectStore, prefix: String, keys: GraphKeys,
        retries: RetryPolicy = .standard
    ) {
        self.store = store
        self.keys = keys
        self.retries = retries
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

    public func directory(
        unless known: ETag? = nil
    ) async throws -> RecordReading<DeviceDirectory> {
        try await read(.directory, unless: known) { DeviceDirectory.read($0, graph: graph) }
    }

    /// Junk may be damage from transit, so it is fetched a second time, and
    /// counts as junk only if that is junk too.
    private func read<Record>(
        _ name: ObjectName, unless known: ETag?, _ parse: (Data) -> RecordContent<Record>
    ) async throws -> RecordReading<Record> {
        let first = try await readOnce(name, unless: known, parse)
        guard case .found(let version) = first, case .junk = version.content else {
            return first
        }
        try await retries.pause(1)
        return try await readOnce(name, unless: known, parse)
    }

    /// A longer status or directory is junk (**permanent**).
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
    public func write(
        _ status: DeviceStatus, over base: ETag?
    ) async throws -> RecordWrite {
        try await write(status.encoded(), as: .status(status.device), over: base)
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
    /// that at most one of them takes effect.
    private func write(
        _ content: Data, as name: ObjectName, over base: ETag?
    ) async throws -> RecordWrite {
        let key = key(name)
        let envelope = try keys.seal(content, as: name)
        var attempt = 0
        while true {
            do {
                switch try await store.put(
                    key, .data(envelope), if: base.map(WriteCondition.unchanged) ?? .absent)
                {
                case .written(let etag): return .written(etag)
                case .refused: return .changed
                }
            } catch let error as ObjectStoreError where error.mayHaveWritten {
                while true {
                    attempt += 1
                    guard attempt < retries.attempts else { throw error }
                    try await retries.pause(attempt)
                    do {
                        guard try await store.head(key)?.etag == base else { return .changed }
                        break
                    } catch let error as ObjectStoreError where error.mayHaveWritten {
                        continue
                    }
                }
            }
        }
    }

    // MARK: Completing the directory

    /// Makes sure that the directory lists `devices`. If it is missing or junk,
    /// also every device that has a status. Call it only when the first-sync
    /// gate has cleared, and with a key that is known to be the graph's: with
    /// another one, a good directory looks like junk and is written over.
    ///
    /// - Returns: the devices that it lists now.
    @discardableResult
    public func addToDirectory(
        _ devices: Set<DeviceID>
    ) async throws -> Set<DeviceID> {
        var wanted = devices
        var hasListed = false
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
