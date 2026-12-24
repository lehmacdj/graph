import Foundation
import GraphLogStore
import GraphStore

extension RemoteGraph {
    /// Retires another device: writes its status with only the retirement changed.
    /// Throws `RetirementUnconfirmed` if it may be retired, and otherwise it isn't.
    /// - Returns: its status, which can have said so before.
    func retire(
        _ device: DeviceID, by own: DeviceID, at wall: Int64
    ) async throws -> DeviceStatus {
        // Whether a write was refused, which can be since it had taken effect.
        var isUnclear = false
        do {
            for attempt in 1...retries.attempts {
                if attempt > 1 { try await retries.pause(attempt - 1) }
                let reading = try await status(of: device)
                isUnclear = false
                guard case .found(let version) = reading else { throw DeviceHasNoStatus() }
                switch version.content {
                case .junk: throw DeviceHasNoStatus()
                case .newerVersion(let number): throw NewerDeviceStatus(version: number)
                case .valid(var status):
                    if status.retired != nil { return status }
                    status.retired = .init(wall: wall, by: own)
                    if case .written = try await writeRetirement(status, over: version.etag) {
                        return status
                    }
                    isUnclear = true
                }
            }
            throw RetirementUnconfirmed()
        } catch {
            try rethrowCancellation(error)
            throw isUnclear ? RetirementUnconfirmed() : error
        }
    }

    /// Writes a status that says that its device is retired.
    func writeRetirement(
        _ status: DeviceStatus, over base: ETag?
    ) async throws -> RecordWrite {
        do {
            return try await write(status, over: base)
        } catch let error as ObjectStoreError where error.mayHaveWritten {
            throw RetirementUnconfirmed()
        }
    }
}

/// No answer says whether the device is retired now.
struct RetirementUnconfirmed: Error {}

/// There is no status, or none that can be used.
struct DeviceHasNoStatus: Error {}

struct NewerDeviceStatus: Error, CustomStringConvertible {
    var version: UInt64

    var description: String {
        "a newer version of the program wrote its status (format \(version)). Update this program "
            + "first (upgrade-needed)"
    }
}
