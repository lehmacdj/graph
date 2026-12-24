import Foundation
import GraphLogStore
import GraphStore

extension RemoteGraph {
    /// Retires another device: writes its status with only the retirement changed.
    /// Throws `RetirementUnconfirmed` if it may be retired, and otherwise it isn't.
    /// - Parameter isUnclear: whether an earlier write may have retired it.
    /// - Parameter begin: as for `write`.
    /// - Returns: its status, which can have said so before.
    func retire(
        _ device: DeviceID, by own: DeviceID, at wall: Int64, isUnclear: Bool = false,
        begin: @Sendable () async throws -> Void
    ) async throws -> DeviceStatus {
        // Also after a write that was refused, which can be since it had taken effect.
        var isUnclear = isUnclear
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
                    if case .written = try await writeRetirement(
                        status, over: version.etag, begin: begin)
                    { return status }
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
        _ status: DeviceStatus, over base: ETag?, begin: @Sendable () async throws -> Void
    ) async throws -> RecordWrite {
        do {
            return try await write(status, over: base, begin: begin)
        } catch let error as ObjectStoreError where error.mayHaveWritten {
            throw RetirementUnconfirmed()
        }
    }
}

/// No answer says whether the device is retired now.
struct RetirementUnconfirmed: Error {
    /// - Parameter name: such as "this device".
    static func description(of name: String) -> String {
        "Couldn't confirm whether \(name) was retired. Check its status after reconnecting "
            + "(retirement-unconfirmed)"
    }
}

/// There is no status, or none that can be used.
struct DeviceHasNoStatus: Error {}

struct NewerDeviceStatus: Error, CustomStringConvertible {
    var version: UInt64

    var description: String {
        "a newer version of the program wrote its status (format \(version)). Update this program "
            + "first (upgrade-needed)"
    }
}
