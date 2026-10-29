import Foundation
import GraphStore


/// One graph's sync state as a client sees it.
struct GraphStatus: Equatable {
    var graphID: GraphID
    var deviceID: DeviceID
    var mode: GraphStore.Mode
    var engineRunning: Bool
    var pendingOperations: UInt64
    var deferred: DeferredSummary
    var invalidOperations: Int64
    /// The engine's clock minus object storage's (ms).
    var clockOffset: Int64?
    var maxDrift: UInt64
    /// The maintenance in progress, or why it can't be read.
    var maintenance: String?
    var lastError: String?
    var notices: [String] = []

    /// Reads the graph without writing to it (not even a new identity for a
    /// copy, which the next program that writes takes).
    static func read(_ directory: URL) async throws -> GraphStatus {
        guard GraphStore.isGraph(directory) else { throw GraphStoreError.notAGraph(directory) }
        let engineRunning = try EngineLock.isHeld(graph: directory)
        let store = try await GraphStore.open(at: directory, readOnly: true)
        let mode = try await store.mode()
        let maintenance: String?
        do {
            maintenance = try await store.maintenance()?.rawValue
        } catch {
            maintenance = describe(error)
        }
        var pending: UInt64 = 0
        if mode == .synced {
            let lastOwn = try await store.lastOwnSeq()
            pending = lastOwn - min(try await store.uploadedSeq(), lastOwn)
        }
        return GraphStatus(
            graphID: store.graphID, deviceID: store.deviceID, mode: mode,
            engineRunning: engineRunning, pendingOperations: pending,
            deferred: try await store.deferredSummary(),
            invalidOperations: try await store.syncInteger("invalid_ops") ?? 0,
            clockOffset: try await store.syncInteger("clock_offset_ms"),
            maxDrift: store.options.maxDrift, maintenance: maintenance,
            lastError: try await store.syncText("last_error"),
            notices: try await store.notices())
    }

    var lines: [String] {
        var lines = ["graph id: \(graphID.hex)", "device id: \(deviceID.hex)"]
        guard mode == .synced else {
            lines.append("mode: local (not synced; ge sync add <dir> syncs it)")
            return lines
        }
        lines.append("engine: " + (engineRunning ? "running" : "not running"))
        if let maintenance { lines.append("maintenance: \(maintenance)") }
        lines.append("pending own operations: \(pendingOperations)")
        var deferredLine = "deferred operations: \(deferred.count)"
        if !deferred.reasons.isEmpty {
            deferredLine += " (" + deferred.reasons.sorted { $0.key < $1.key }
                .map { "\($0.key): \($0.value)" }.joined(separator: ", ") + ")"
        }
        lines.append(deferredLine)
        if let skew = deferred.maxSkew {
            lines.append("warning: operations from a device whose clock is "
                + "\(Self.seconds(Int64(clamping: skew))) ahead of this one are waiting until "
                + "this clock catches up")
        }
        if invalidOperations > 0 {
            lines.append("invalid operations (applied as empty): \(invalidOperations)")
        }
        if let offset = clockOffset {
            var line = "clock offset from object storage: \(offset >= 0 ? "+" : "-")"
                + Self.seconds(offset.magnitude)
            if offset.magnitude > maxDrift / 2 {
                line += " (warning: more than half the allowed drift of "
                    + "\(Self.seconds(maxDrift)); check this Mac's date and time settings)"
            }
            lines.append(line)
        }
        if let lastError { lines.append("last error: \(lastError)") }
        lines += notices.map { "notice: \($0)" }
        if !notices.isEmpty {
            lines.append("(ge sync dismiss <dir> dismisses the notices)")
        }
        return lines
    }

    private static func seconds(_ millis: some BinaryInteger) -> String {
        let value = Double(millis) / 1000
        return value.formatted(.number.precision(.fractionLength(0...1))) + " s"
    }
}
