import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// Learns from the bucket which devices there are and what each has announced
/// (docs/storage-sync-next/discovery-and-upload.md, Discovery, steps 1 and 2).
/// One of these lives as long as its engine runs. What it remembers, such as
/// the versions of the objects that it read, isn't stored.
public actor Discovery {
    private let remote: RemoteGraph
    private let store: LogStore

    /// What a discovery found besides what it recorded.
    public struct Report: Sendable, Equatable {
        /// Devices whose status this version can't read.
        public var needsUpgrade: Set<DeviceID> = []
        public var directoryNeedsUpgrade = false
        /// Devices whose status couldn't be downloaded, and why. The next
        /// discovery tries again.
        public var failures: [DeviceID: String] = [:]

        public init() {}
    }

    private var directory: (etag: ETag, devices: Set<DeviceID>)?
    private var statuses: [DeviceID: (etag: ETag, needsUpgrade: Bool)] = [:]

    public init(remote: RemoteGraph, store: LogStore) {
        self.remote = remote
        self.store = store
    }

    /// Reads the directory and the status of every device in it, this one's
    /// included, and records the statuses that changed.
    public func run() async throws -> Report {
        var report = Report()
        for device in try await readDirectory(&report).sorted() {
            do {
                try await readStatus(device)
            } catch let error as ObjectStoreError {
                report.failures[device] = error.description
            }
            if statuses[device]?.needsUpgrade == true { report.needsUpgrade.insert(device) }
        }
        return report
    }

    private func readDirectory(_ report: inout Report) async throws -> Set<DeviceID> {
        let own = try await store.deviceID()
        let known = Set(try await store.devices().map(\.device)).union([own])
        switch try await remote.directory(unless: directory?.etag) {
        case .unchanged:
            break
        case .found(let version):
            switch version.content {
            case .valid(let content): directory = (version.etag, content.devices)
            case .junk: directory = nil
            case .newerVersion:
                // Go on with the devices that this one knows.
                report.directoryNeedsUpgrade = true
                try await store.addNotice(
                    .upgradeNeeded,
                    "a newer version of the program changed the list of the graph's devices, so "
                        + "new devices aren't seen until this program is updated (upgrade-needed)")
                return known
            }
        case .absent:
            directory = nil
        }
        if let directory, directory.devices.isSuperset(of: known) { return directory.devices }
        // The next discovery reads the version that this writes.
        return try await remote.addToDirectory(known)
    }

    private func readStatus(_ device: DeviceID) async throws {
        switch try await remote.status(of: device, unless: statuses[device]?.etag) {
        case .unchanged: return
        case .absent: statuses[device] = nil
        case .found(let version):
            switch version.content {
            case .valid(let status):
                try await store.record(DeviceRecord(status, seen: version.lastModified))
                statuses[device] = (version.etag, false)
            case .newerVersion:
                statuses[device] = (version.etag, true)
                try await store.addNotice(
                    .upgradeNeeded,
                    "the status of device \(device.hex) was written by a newer version, so its "
                        + "changes wait for an update of this program (upgrade-needed)")
            case .junk(let reason):
                statuses[device] = (version.etag, false)
                try await store.addNotice(
                    .invalidDeviceStatus,
                    "the status of device \(device.hex) in the remote can't be used, so its new "
                        + "changes aren't seen at once: \(reason) (invalid-device-status)")
            }
        }
    }
}

extension DeviceRecord {
    init(_ status: DeviceStatus, seen: Date) {
        self.init(
            device: status.device, name: status.name, program: status.program,
            count: status.count, lastIDs: status.lastIDs.sorted(),
            seen: Int64((seen.timeIntervalSince1970 * 1_000).rounded()),
            retired: status.retired.map { .init(wall: $0.wall, by: $0.by) })
    }
}
