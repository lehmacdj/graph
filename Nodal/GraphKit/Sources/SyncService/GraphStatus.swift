import Foundation
import GraphLogStore
import GraphStore
import GraphSync

extension GraphSyncState {
    /// With what the configuration says of the graph, and what keeps the service from syncing it.
    public init(
        of store: LogStore, _ configuration: ServiceConfiguration, _ context: ServiceContext
    ) async throws {
        let path = store.directory.path
        try await self.init(
            of: store, configuration.graph(directory: path)?.graph,
            unreadableEntry: configuration.unreadable(directory: path)?.reason)
        // No engine runs without an entry, so a recovery holds the lock.
        if !isConfigured, unreadableEntry == nil { (isRunning, activity) = (false, EngineActivity()) }
        guard let entry = configuration.graph(directory: path), isSynced, !isRetired,
            !entry.graph.isStopped
        else { return }
        let refusal = LogStore.writeRefusal(in: store.directory).map { describe($0) }
        if isRunning {
            if let refusal { lastErrors.append(refusal) }
        } else {
            obstacle = refusal ?? context.obstacle(to: entry)
            placeWarning = context.places.warning(for: store.directory)
        }
    }
}

/// What `ge sync status` and the app show of one graph
/// (docs/storage-sync-next/commands-and-configuration.md, `ge sync`).
public enum GraphStatus {
    /// - Parameter advice: for whom the lines say what to do. The app shows the problems, the place,
    ///   the ids, the devices and `GraphSyncState.line` by themselves, so its lines are without
    ///   what those say.
    /// - Parameter status: if somebody has just read it, since that reads the whole log.
    public static func lines(
        of path: String, _ configuration: ServiceConfiguration, _ context: ServiceContext,
        advice: SyncAdvice, status: SyncStatus? = nil
    ) async throws -> [String] {
        let entry = configuration.graph(directory: path)
        let unreadable = configuration.unreadable(directory: path)
        let directory = URL(filePath: path, directoryHint: .isDirectory)
        var lines: [String] = []
        func say(_ line: String) { lines.append(line) }
        let isWhole = advice == .ge
        let remote = isWhole ? entry.map { "remote: \($0.remote.remote)" } : nil
        if entry?.graph.isStopped == true || unreadable != nil,
            !FileManager.default.fileExists(atPath: path)
        {
            return [remote].compactMap(\.self) + GraphSyncState(entry?.graph, unreadableEntry: unreadable?.reason)
                .problems(of: directory, advice: advice).map { "problem: \($0.text)" }
                + ["the directory is gone, so there is nothing to sync"]
        }
        if let entry { try checkGraph(of: entry) } else { try checkGraph(at: path) }
        let store = try LogStore(at: directory, options: .service, readOnly: true)
        let state = try await store.syncState()
        var short = try await GraphSyncState(of: store, configuration, context)
        let status = if let status { status } else { try await store.syncStatus() }
        // The app's own count can miss changes that wait.
        short.unsent = status.unsent
        let problems = short.problems(of: store.directory, advice: advice)
        let isServiceMissing = problems.contains { $0.code == "sync-service-not-running" }
        if isWhole {
            if state.mode == .synced { say(short.line(problems)) }
            if let awaited = short.whatIsAwaited(advice: advice) { say(awaited) }
            if let remote { say(remote) }
            for problem in problems {
                // The line about the engine says that, and this is what says more.
                if problem.code == "sync-service-not-running" { continue }
                say("problem: \(problem.text)")
            }
            say("graph id: \(state.graph.hex)")
        }
        if state.mode == .local {
            say("local, not synced" + (entry != nil || !isWhole
                ? "" : " (\(shellCommand("ge sync add", shellQuoted(path))) syncs it)"))
        } else if isWhole {
            say("engine: " + (!short.isRunning ? "not running"
                + (isServiceMissing ? short.startAdvice(of: store.directory, for: advice) : "")
                : state.maintenance == .rebuilding ? "not syncing until the rebuild ends"
                : "running"))
        }
        lines += try await work(store, state, status, isWhole: isWhole)
        if state.mode == .synced {
            lines += bucket(state, status, isWhole ? shellQuoted(path) : nil)
        }
        say("log: \(count(status.changes, "change")), "
            + status.logSize.formatted(
                .byteCount(style: .file, spellsOutZero: false).locale(english)))
        guard isWhole, state.mode == .synced else { return lines }
        let isKeyNeeded = short.notices.contains { $0.hasPrefix(NoticeKind.keyNeeded.rawValue) }
        say("key id: \(state.key?.hex ?? "not known yet")"
            + (isKeyNeeded ? ", which this device needs and doesn't have" : ""))
        say("devices:")
        for device in status.devices { say("  " + line(of: device, status)) }
        if status.devices.isEmpty { say("  none known yet") }
        return lines
    }

    /// What goes on, and which changes wait.
    private static func work(
        _ store: LogStore, _ state: SyncState, _ status: SyncStatus, isWhole: Bool
    ) async throws -> [String] {
        var lines: [String] = []
        if isWhole, let history = try await store.historyProgress() { lines.append(history.description) }
        if isWhole, state.mode == .local, state.maintenance == .rebuilding {
            lines.append("The graph is being rebuilt. It is incomplete until this is done")
        }
        if status.isLongWriteRunning { lines.append("a large change is being written") }
        if let repair = state.repair {
            lines.append(repair == .reading
                ? "repair: reading what the bucket holds, "
                    + "\(count(status.segmentsRead, "segment")) so far"
                : "repair: sending what the bucket lacks")
        }
        if isWhole, let unsent = unsent(status) { lines.append("not sent: \(unsent)") }
        if isWhole, status.hasLost {
            lines.append("damage took changes out of the log. "
                + "\(shellCommand("ge sync rebuild", shellQuoted(store.directory.path))) gets back "
                + "what the bucket has of them, or says what helps (log-incomplete)")
        }
        if status.pending > 0 {
            let verb = status.pending == 1 ? "isn't" : "aren't"
            lines.append("\(count(status.pending, "change")) \(verb) applied yet"
                + (state.lastErrors.isEmpty ? "" : ", and the problem above says why"))
        }
        if status.waitingForUpdate > 0 {
            let verb = status.waitingForUpdate == 1 ? "waits" : "wait"
            lines.append("\(count(status.waitingForUpdate, "change")) \(verb) for an update")
        }
        if status.invalid > 0 { lines.append("invalid: \(count(status.invalid, "change"))") }
        return lines
    }

    private static func bucket(
        _ state: SyncState, _ status: SyncStatus, _ word: String?
    ) -> [String] {
        var lines: [String] = []
        if let time = state.lastListing {
            let date = shownDate(milliseconds: time)
            lines.append(status.missing.isEmpty
                ? "the bucket lacked no change on \(date)"
                : "the bucket lacked \(count(status.missing.count, "change")) on \(date), and this "
                    + "device holds \(shownNumber(status.missing.held)) of them"
                    + (status.missing.held == 0 ? "" : word.map {
                        " (" + (state.isRetired ? "after \(shellCommand("ge sync rejoin", $0)), " : "")
                            + "\(shellCommand("ge sync repair", $0)) sends those)"
                    } ?? ""))
        }
        if let offset = status.clockOffset {
            let seconds = offset.magnitude / 1_000
            lines.append(seconds < 5
                ? "clock: the same as the object storage's"
                : "clock: \(shownNumber(Int(seconds))) s \(offset > 0 ? "ahead of" : "behind") the "
                    + "object storage's")
        }
        if state.isRetired, let own = status.devices.first(where: \.isOwn) {
            lines.append("this device is \(retirement(own))")
        }
        return lines
    }

    /// Nil if nothing is marked as not sent, and no repair goes on.
    private static func unsent(_ status: SyncStatus) -> String? {
        if status.unsent == 0, status.returnedFiles == 0, status.repair == nil { return nil }
        let atMost = status.unsent == LogStore.mostUnsentCounted ? "at least " : ""
        let changes = atMost + count(status.unsent, "change")
            + (status.unsentWithFiles == 0
                ? "" : ", of which \(shownNumber(status.unsentWithFiles)) with files to send first")
        if status.returnedFiles == 0 { return changes }
        let files = count(status.returnedFiles, "file") + " that the bucket lacked"
        return status.unsent == 0 ? files : "\(files), and \(changes)"
    }

    /// Longer than that without a sign, a device shows as inactive.
    private static let silence: TimeInterval = 30 * 86_400

    /// What the status says of one of the graph's devices.
    public static func line(of device: SyncStatus.Device, _ status: SyncStatus) -> String {
        let label = device.label
        if device.record.retired != nil { return "\(label): \(retirement(device))" }
        let seen = Date(timeIntervalSince1970: Double(device.record.seen) / 1_000)
        let ago = GraphSyncState.ago(seen)
        let state = !device.isOwn ? device.isBehind ? ", behind" : ""
            : status.isEverythingSent ? ", everything is sent"
            : status.repair != nil ? ", the repair of the bucket hasn't ended"
            : ", " + [
                unsent(status).map { "\($0) not sent" },
                status.missing.held == 0
                    ? nil : "the bucket lacks \(count(status.missing.held, "change")) that it holds",
                status.hasLost ? "it isn't known whether everything was sent" : nil,
            ].compactMap(\.self).joined(separator: ", and ")
        return "\(label): synced \(ago)\(state)" + (-seen.timeIntervalSinceNow > silence ? ", inactive" : "")
    }

    private static func retirement(_ device: SyncStatus.Device) -> String {
        guard let retired = device.record.retired else { return "" }
        return "retired \(shownDate(milliseconds: retired.wall)) from \(device.retiredBy ?? "?")"
    }

    static func count(_ number: Int, _ what: String) -> String {
        "\(shownNumber(number)) \(what)\(number == 1 ? "" : "s")"
    }
}

let english = Locale(identifier: "en_US")

func shownNumber(_ number: Int) -> String { number.formatted(.number.locale(english)) }

func shownSize(_ bytes: UInt64) -> String {
    Int64(clamping: bytes).formatted(.byteCount(style: .file).locale(english))
}

private func shownDate(milliseconds: Int64) -> String {
    Date(timeIntervalSince1970: Double(milliseconds) / 1_000).shown
}
