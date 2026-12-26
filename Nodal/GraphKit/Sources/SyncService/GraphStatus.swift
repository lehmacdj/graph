import Foundation
import GraphLogStore
import GraphStore
import GraphSync

/// What `status` shows of one graph
/// (docs/storage-sync-next/commands-and-configuration.md, `ge sync`).
enum GraphStatus {
    static func show(
        _ path: String, _ entry: GraphConfiguration?, _ say: (String) -> Void
    ) async throws {
        let word = shellQuoted(path)
        if let entry { say("remote: \(entry.remote.remote)") }
        if let entry, entry.graph.isStopped {
            if let date = entry.pausedSince {
                say("paused since \(date.shown) (ge sync resume \(word) starts it again)")
            }
            for mark in entry.recoveries {
                say("a \(mark.kind.rawValue) began on \(mark.since.shown), and nothing syncs until it "
                    + "ends (if it was interrupted, ge sync resume \(word) starts syncing again)")
            }
            if !FileManager.default.fileExists(atPath: path) {
                return say("the directory is gone, so there is nothing to sync")
            }
        }
        try checkGraph(at: path)
        let store = try LogStore(
            at: URL(filePath: path, directoryHint: .isDirectory), options: .service,
            readOnly: true)
        let state = try await store.syncState()
        let status = try await store.syncStatus()
        if entry == nil {
            say("not configured"
                + (state.isMergePending ? "" : " (ge sync add \(word) syncs it)"))
        }
        say("graph id: \(state.graph.hex)")
        if state.mode == .local {
            say("local, not synced")
        } else {
            let isRunning = try EngineLock.isHeld(graph: store.directory)
            say("engine: " + (!isRunning ? "not running"
                : state.maintenance == .rebuilding ? "not syncing until the rebuild ends"
                : "running"))
        }
        if let error = state.lastError { say("last error: \(error)") }
        if state.isMergePending { say("\(LogStoreError.mergePending(store.directory))") }
        for text in try await work(store, state, status) { say(text) }
        if state.mode == .synced {
            for text in bucket(state, status, word) { say(text) }
        }
        let notices = try await store.notices()
        for notice in notices { say("notice: \(notice)") }
        if !notices.isEmpty { say("(ge sync dismiss \(word) dismisses the notices)") }
        say("log: \(count(status.changes, "change")), "
            + status.logSize.formatted(
                .byteCount(style: .file, spellsOutZero: false).locale(english)))
        guard state.mode == .synced else { return }
        let isKeyNeeded = notices.contains { $0.hasPrefix(NoticeKind.keyNeeded.rawValue) }
        say("key: \(state.key?.hex ?? "not known yet")"
            + (isKeyNeeded ? ", which this device needs and doesn't have" : ""))
        say("devices:")
        for device in status.devices { say("  " + row(device, status)) }
        if status.devices.isEmpty { say("  none known yet") }
    }

    /// What goes on, and which changes wait.
    private static func work(
        _ store: LogStore, _ state: SyncState, _ status: SyncStatus
    ) async throws -> [String] {
        var lines: [String] = []
        if let history = try await store.historyProgress() { lines.append(history.description) }
        if state.maintenance == .rebuilding { lines.append("The graph is being rebuilt") }
        if status.isLongWriteRunning { lines.append("a large change is being written") }
        if let repair = state.repair {
            lines.append(repair == .reading
                ? "repair: reading what the bucket holds, "
                    + "\(count(status.segmentsRead, "segment")) so far"
                : "repair: sending what the bucket lacks")
        }
        if state.repair != nil || status.unsent > 0 {
            lines.append("not sent: \(unsent(status))")
        }
        if status.waitingForUpdate > 0 {
            let verb = status.waitingForUpdate == 1 ? "waits" : "wait"
            lines.append("\(count(status.waitingForUpdate, "change")) \(verb) for an update")
        }
        if status.invalid > 0 { lines.append("invalid: \(count(status.invalid, "change"))") }
        return lines
    }

    private static func bucket(
        _ state: SyncState, _ status: SyncStatus, _ word: String
    ) -> [String] {
        var lines: [String] = []
        if let time = state.lastListing {
            let date = shownDate(milliseconds: time)
            lines.append(status.missing.isEmpty
                ? "the bucket lacked nothing on \(date)"
                : "the bucket lacked \(count(status.missing.count, "change")) on \(date), and this "
                    + "device holds \(shownNumber(status.missing.held)) of them (ge sync repair "
                    + "\(word) sends those)")
        }
        if let offset = status.clockOffset {
            let seconds = offset.magnitude / 1_000
            lines.append(seconds < 5
                ? "clock: the same as the object storage's"
                : "clock: \(shownNumber(Int(seconds))) s \(offset > 0 ? "ahead of" : "behind") the "
                    + "object storage's"
                    + (SyncStatus.isClockWrong(by: offset) ? ", so edits made here will show a wrong time "
                        + "(clock-offset)" : ""))
        }
        if state.isRetired, let own = status.devices.first(where: \.isOwn) {
            lines.append("this device is \(retirement(own)). ge sync rejoin \(word) makes it a new "
                + "device (device-retired)")
        }
        return lines
    }

    private static func unsent(_ status: SyncStatus) -> String {
        let atMost = status.unsent == LogStore.mostUnsentCounted ? "at least " : ""
        return atMost + count(status.unsent, "change")
            + (status.unsentWithFiles == 0
                ? "" : ", of which \(shownNumber(status.unsentWithFiles)) with files to send first")
    }

    /// Longer than that without a sign, a device shows as inactive.
    private static let silence: TimeInterval = 30 * 86_400

    private static func row(_ device: SyncStatus.Device, _ status: SyncStatus) -> String {
        let label = device.label
        if device.record.retired != nil { return "\(label): \(retirement(device))" }
        let seen = Date(timeIntervalSince1970: Double(device.record.seen) / 1_000)
        let age = max(0, -seen.timeIntervalSinceNow)
        let ago = age < 60 ? "just now"
            : seen.formatted(.relative(presentation: .numeric, unitsStyle: .wide).locale(english))
        let state = device.isOwn
            ? status.unsent == 0 ? ", everything is sent" : ", \(unsent(status)) not sent"
            : device.isBehind ? ", behind" : ""
        return "\(label): synced \(ago)\(state)" + (age > silence ? ", inactive" : "")
    }

    private static func retirement(_ device: SyncStatus.Device) -> String {
        guard let retired = device.record.retired else { return "" }
        return "retired \(shownDate(milliseconds: retired.wall)) from \(device.retiredBy ?? "?")"
    }

    private static func count(_ number: Int, _ what: String) -> String {
        "\(shownNumber(number)) \(what)\(number == 1 ? "" : "s")"
    }
}

private let english = Locale(identifier: "en_US")

func shownNumber(_ number: Int) -> String { number.formatted(.number.locale(english)) }

func shownSize(_ bytes: UInt64) -> String {
    Int64(clamping: bytes).formatted(.byteCount(style: .file).locale(english))
}

private func shownDate(milliseconds: Int64) -> String {
    Date(timeIntervalSince1970: Double(milliseconds) / 1_000).shown
}
