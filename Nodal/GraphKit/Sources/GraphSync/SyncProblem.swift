import Foundation
import GraphLogStore
import GraphStore

/// For whom a text says what to do about a problem.
public enum SyncAdvice: Sendable, Equatable {
    /// A user of a Mac, for whom it names commands of `ge`.
    case ge
    /// A user of the app, for whom it names what is in the sync settings.
    case app
}

extension SyncAdvice {
    /// What the app calls the same as a command of `ge sync`. All but "Look now" are in the sync
    /// settings.
    private static let names = [
        ("add", "Enable sync"), ("set-credentials", "Credentials"), ("status", "Status"),
        ("now", "Look now"),
        ("dismiss", "Dismiss notices"), ("repair", "Repair the bucket"),
        ("rebuild", "Rebuild this graph"), ("pause", "Pause"), ("resume", "Resume"),
        ("retire", "Retire this device"), ("rejoin", "Rejoin as a new device"),
        ("all-files", "Keep all files on this device"),
    ]

    /// What the app says in place of a text that isn't only about the name of a command: what
    /// `ge sync status` shows is in several sections of the sync settings, and the app has fields
    /// where a command asks.
    private static let sentences = [
        ("\\bge sync status on the device that wrote (it|them) says\\b",
            "The sync settings of the device that wrote $1 say"),
        ("\\bge sync status on a device that syncs it shows it\\b",
            "the sync settings of a device that syncs it show it"),
        ("\\bge sync status lists\\b", "“Devices” in the sync settings lists"),
        ("\\. ge sync status shows what it has\\b", ""),
        ("\\bgive (it|the SAS) to ge sync set-credentials when it asks for it(?:, and|\\.) "
            + "[Rr]emove it from the history of your shell\\b", "enter $1 under “Credentials”"),
        ("\\bge sync retire without a device\\b", "ge sync retire"),
        ("\\brun ge sync add with its new path\\b", "open the graph where it is now and choose ge sync add"),
        ("\\bthis command stopped waiting\\b", "this app stopped waiting"),
    ]

    /// What iOS says of the sync service, which it doesn't have: the app itself syncs while it is
    /// open. The last ones hold for whatever the ones before leave.
    private static let withoutService = [
        ("\\bWaiting for the sync service to begin (the \\w+)", "Waiting for $1 to begin"),
        ("\\bWaiting for the sync service\\b", "Waiting until that is done"),
        ("\\bThe sync service isn't running\\b", "Sync isn't running"),
        ("\\bLet the sync service run first\\b", "Let the graph sync first"),
        (": the sync service is stopped, or the graph is paused\\b", ". The graph may be paused"),
        ("\\bThe sync service doesn't say what is in its way\\b", "Nothing says what is in the way"),
        ("\\bThe sync service tries it again by itself, at least once an hour\\b",
            "This app tries it again by itself while it is open"),
        ("\\bwhen the sync service runs\\b", "while this app is open"),
        ("\\bthis computer slept\\b", "this device slept"),
        ("\\bThe sync service\\b", "This app"), ("\\bthe sync service\\b", "this app"),
    ]

    /// What the app says of a rebuild into a new graph, for which it has no action yet. Whoever has
    /// no terminal can only keep the graph.
    static func ofNewGraph(hasTerminal: Bool) -> String {
        hasTerminal
            ? "In a terminal, ge \(RebuildRefusal.newGraph), by its command sync rebuild --into"
            : "This app can't make a new graph of what can still be read yet, so don't delete the app: "
                + "that deletes its graphs too"
    }

    /// How to start the sync service, to follow "sync isn't running". Empty on iOS, where there is
    /// none.
    public var serviceStart: String { serviceStart(hasService: Self.isOnMac) }
    func serviceStart(hasService: Bool) -> String {
        if !hasService { return "" }
        return ". Turn on “Sync service” in the sync settings\(self == .ge ? " of Nodal" : ""), or off "
            + "and on again if it is on"
    }

    /// `os(iOS)` also holds for the app on a Mac.
    #if os(macOS) || targetEnvironment(macCatalyst)
    private static let isOnMac = true
    #else
    private static let isOnMac = false
    #endif

    /// An error of whatever reads or writes a graph, for this user.
    public func adapted(_ text: String) -> String {
        guard self == .app else { return text }
        return text.replacing(GraphStoreError.adviceOnDamage,
            with: "“Rebuild this graph” in the sync settings repairs it, or says what helps")
    }

    /// A text of the engine or of an action, which names commands of `ge` and paths, for this
    /// user. The app calls a graph by its name.
    public func adapted(_ text: String, of directory: URL) -> String {
        adapted(text, of: directory, hasTerminal: Self.isOnMac)
    }

    package func adapted(_ text: String, of directory: URL, hasTerminal: Bool) -> String {
        guard self == .app else { return text }
        var text = adapted(text)
        func replace(_ pattern: String, _ template: String) {
            text = text.replacingOccurrences(of: pattern, with: template, options: .regularExpression)
        }
        replace("`ge sync rebuild [^`]* --into [^`]*` \(RebuildRefusal.newGraph)",
            Self.ofNewGraph(hasTerminal: hasTerminal))
        replace("The graph can also be joined again beside it\\b",
            "“Join a synced graph…” in the list of graphs joins the graph again beside it")
        if !hasTerminal {
            replace("If the sync service still syncs this graph, (`[^`]*`) is shorter: it sends",
                "If this graph still syncs, $1 sends")
            // The Files app doesn't show it.
            replace("\\bKeep the directory\\b", "Keep the graph")
            // So nobody can move it away either, and a removal is refused while the entry names
            // another place. That leaves the way back.
            replace(
                "\\bIf the configuration is wrong, (`[^`]*`(?: \\(and --region[^)]*\\))?) corrects it\\. "
                    + "Otherwise stop its syncing with `[^`]*`, quit the programs that have it open, "
                    + "move the directory away, and join the other one again\\. Nothing is lost then, "
                    + "since nothing was written here",
                "Name the place that it syncs with again with $1. The graph reads the rest of its "
                    + "history there, and can go to the other place after that")
        }
        replace("`(ge [^`]*)`", "$1")
        // The system shows one directory with and without /private.
        let short = directory.resolvingSymlinksInPath().path
        let paths = Set([directory.path, short, "/private\(short)"]).sorted { $0.count > $1.count }
            .flatMap { ["'\($0)'", shellQuoted($0), $0] }
            .map(NSRegularExpression.escapedPattern).joined(separator: "|")
        let path = "(?:\(paths))(?!\\w)"
        let region = "(?: \\(and --region[^)]*\\))?"
        let options = "(?: --(?:endpoint|bucket|prefix|region) (?:'[^'`]*'|[^\\s`]+))*" + region
        let end = "[\"`]?\(region)"
        replace("\\bge sync status \(path) shows it\\b", "The sync settings show it")
        for (pattern, sentence) in Self.sentences { replace(pattern, sentence) }
        // The app can't move a graph that has no entry.
        replace("\\bRun ge sync repair \(path)\(options), or move the directory back\\b",
            "Move the directory back")
        replace("[\"`]?\\bge sync retire \(path) [0-9a-f]{6}\\b\(end)", "“Retire” in the sync settings")
        replace("[\"`]?\\bge sync join --merge \(path) ([0-9a-f]+)\(options)\(end)",
            "“Merge into another graph” in the sync settings (graph id $1)")
        // Only a graph that is configured already is told the bucket.
        replace("[\"`]?\\bge sync add \(path)(?= --endpoint [^<])\(options)\(end)",
            "“Change the storage” in the sync settings")
        replace("ge sync join --merge\\b(?: \(path) <graph id>\(options))?",
            "“Merge into another graph” in the sync settings")
        replace("\\buntil (ge sync resume(?: \(path))?)$", "until you choose $1")
        replace("\\bge sync retire(?: \(path))? --force\\b", "--force")
        replace("[\"`]?\\bge sync forget\\b(?: \(path))?\(end)", "“Forget” in the list of graphs")
        replace("\\bge sync now(?: \(path))? --large-files\\b",
            "“Send over mobile data” in the sync settings")
        for (command, name) in Self.names {
            replace("[\"`]?\\bge sync \(command)\\b(?: \(path))?\(options)\(end)",
                "“\(name)” "
                    + (command == "now" ? "behind the cloud symbol in the toolbar" : "in the sync settings"))
        }
        replace(": give --merge to do that\\b", ". Choose another name for the new one")
        replace("--force\\b", "“Retire without sending”")
        replace("\\banswer no\\b", "cancel")
        // On iOS nobody can read it.
        replace(", and its log has the reason if that takes long", "")
        replace("\\bon this Mac\\b", "on this device")
        if !hasTerminal {
            for (pattern, sentence) in Self.withoutService { replace(pattern, sentence) }
        }
        replace(path, NSRegularExpression.escapedTemplate(for: "“\(directory.lastPathComponent)”"))
        return text
    }
}

/// Something that keeps a graph from syncing as it should. `ge` has the same cases and words for
/// its warnings (DAL/Log/SyncWarnings.hs), and shared/sync-problems.json checks both.
public struct SyncProblem: Sendable, Equatable {
    public enum Kind: String, Sendable {
        /// Someone has to do something about it.
        case repair
        /// It can end by itself.
        case waits
        /// What the user chose keeps the graph from syncing: a pause or a recovery.
        case notSyncing
    }

    public var code: String
    public var kind: Kind
    /// What is wrong, and what to do about it, with the code at the end.
    public var text: String
    /// What is wrong in a few words, without a code.
    public var short: String
    /// Whether nothing is wrong, such as that a device was retired.
    public var isNews = false
}

extension GraphSyncState {
    /// The first one is the most important.
    /// - Parameter now: an error counts as one that ends by itself for a day. Nothing waits for
    ///   that, so whoever shows the problems asks again.
    public func problems(
        of directory: URL, advice: SyncAdvice, now: Date = .now, timeZone: TimeZone = .current
    ) -> [SyncProblem] {
        var problems: [SyncProblem] = []
        func add(
            _ code: String, _ kind: SyncProblem.Kind, _ short: String, _ text: String,
            isNews: Bool = false
        ) {
            problems.append(SyncProblem(
                code: code, kind: kind, text: "\(text) (\(code))", short: short, isNews: isNews))
        }
        func command(_ name: String) -> String {
            advice.adapted(shellCommand("ge sync", name, shellQuoted(directory.path)), of: directory)
        }
        func todo(_ name: String, _ does: String) -> String { "\(command(name)) \(does)" }
        // Nothing at 0, which can be wrong.
        let waiting = isSynced
            ? unsent.flatMap {
                $0 > 0 ? "; \(Self.changes($0, "unsynced"))" : nil
            } ?? "" : ""
        // Both need no engine to be known, and so a local graph has them too.
        if let origin {
            let isStopped = pausedSince != nil || !recoveries.isEmpty
            add("move-pending", isStopped ? .notSyncing : .repair, "A \(origin.kind.name) isn't finished",
                advice.adapted(origin.text(directory, isStopped: isStopped), of: directory) + waiting)
        }
        // An engine records it itself.
        if let remoteHasChanged, !isRunning {
            add("remote-changed", .repair, "The sync settings name another place",
                advice.adapted(remoteHasChanged.text(waiting: waiting), of: directory))
        }
        let unreadable = {
            guard let unreadableEntry else { return }
            add("unreadable-entry", .repair, "The sync configuration can't be read",
                "the sync configuration has an entry for this graph that can't be read, since "
                + "\(unreadableEntry)\(waiting). " + advice.adapted(
                    GraphSyncState.addCommand(directory.path, isBucketKnown: isBucketKnown)
                        + " replaces it", of: directory))
        }
        let lost = {
            guard hasLostChanges else { return }
            add("log-incomplete", .repair, "Damage took changes out of the log",
                "damage took changes out of the log. "
                + todo("rebuild", isSynced
                    ? "gets back what the bucket has of them, or says what helps"
                    : "goes on without them if nothing of them shows in the graph, or says what helps"))
        }
        // Each of them alone keeps the graph from syncing.
        let stopped = {
            if let pausedSince {
                add("graph-paused", .notSyncing,
                    "Paused since \(Self.day(pausedSince, now: now, in: timeZone))",
                    "syncing this graph is paused since \(pausedSince.shown(in: timeZone))\(waiting). "
                    + todo("resume", "starts it again"))
            }
            for mark in recoveries {
                let kind = mark.kind.rawValue
                add("recovery-unfinished", .notSyncing, "Waiting for the end of a \(kind)",
                    "syncing this graph waits for the end of a \(kind) that began on "
                    + "\(mark.since.shown(in: timeZone))\(waiting). If the \(kind) was interrupted, "
                    + todo("resume", "starts syncing again"))
            }
        }
        guard isSynced else {
            unreadable()
            lost()
            return problems
        }
        // A rejoin is refused until the graph is where its configuration names it.
        if isRetired, problems.isEmpty, !(isRunning && lastErrors.contains(where: RemoteHasChanged.isOne)) {
            // A rejoin needs an engine.
            let isStopped = !isRunning && (pausedSince != nil || !recoveries.isEmpty)
            let first = isStopped ? "resume" : !isRunning && !isConfigured ? "add" : nil
            add("device-retired", .repair, "This device is retired",
                "this device is retired from the graph, so changes made here reach no other device; "
                + (first.map { "after \(command($0)), " } ?? "") + todo("rejoin", "makes it a new device"))
            if isStopped { stopped() }
        } else if !isRunning {
            stopped()
            unreadable()
            if !problems.isEmpty {
            } else if !isConfigured {
                add("not-configured", .repair, "Syncing isn't set up on this device",
                    "this graph is synced, but syncing isn't set up for it on this device\(waiting). "
                    + todo("add", "configures it"))
            } else {
                add("sync-service-not-running", .repair, "Sync isn't running",
                    "sync isn't running\(waiting)\(startAdvice(of: directory, for: advice))"
                    // the sync settings are what shows this
                    + (advice == .ge ? ". " + todo("status", "says more") : ""))
            }
        }
        lost()
        if let offset = clockOffset, SyncStatus.isClockWrong(by: offset) {
            let seconds = "\(offset.magnitude / 1_000) s"
            add("clock-offset", .repair,
                "This device's clock is \(seconds) \(offset > 0 ? "ahead" : "behind")",
                "this device's clock is \(seconds) \(offset > 0 ? "ahead of" : "behind") the object "
                    + "storage's, so edits made here will show a wrong time")
        }
        // The engine records the retirement too, and what `remoteHasChanged` says, which can be over
        // since.
        var lastErrors = lastErrors.filter {
            !(isRetired && $0.hasSuffix("(device-retired)"))
                && !(!isRunning && RemoteHasChanged.isOne($0))
        }
        // Without an engine, room alone doesn't help.
        if isDiskFull, isRunning, !isRetired, !lastErrors.contains(where: Self.isAboutAFullDisk) {
            lastErrors.insert(Self.fullDisk, at: 0)
        }
        if let lastError = lastErrors.asOneText {
            // An address with a mistake looks like a lost connection too, but doesn't get better.
            // While nothing tries, the time doesn't count.
            let isStopped = !isRunning && (pausedSince != nil || !recoveries.isEmpty)
            let longSince = failingSince.flatMap {
                !isStopped && now.timeIntervalSince($0) >= 86_400 ? $0 : nil
            }
            let isPassing = lastErrors.allSatisfy(Self.isPassing)
            let needsSpace = lastErrors.allSatisfy { Self.isPassing($0) || LacksSpace.isOne($0) }
            let isOffline = lastErrors.contains(where: Self.isAboutTheConnection)
            add("sync-error", isPassing && longSince == nil ? .waits : .repair,
                (!isPassing
                    ? (needsSpace ? "Too little space for all files"
                        : lastErrors.contains(where: Self.isAboutAFullDisk) ? "The disk is full"
                        : "Syncing failed")
                    : isOffline ? "No connection"
                    : lastErrors.contains(where: Self.isAboutACutRequest) ? "Bad connection"
                    : lastErrors.contains(where: NotAllSent.isOne)
                    ? (longSince == nil ? "Not everything is sent yet" : "Not everything was sent")
                    : "Bucket offline")
                    + (longSince == nil ? "" : " for more than a day"),
                (longSince.map {
                    "syncing the graph has failed for more than a day, since \($0.shown(in: timeZone))"
                } ?? "syncing the graph failed") + ": \(advice.adapted(lastError, of: directory))")
        }
        // An engine without the key records that as both, and would add a dismissed notice again.
        for notice in notices where !lastErrors.contains(where: { notice.hasSuffix(": \($0)") }) {
            var text = advice.adapted(notice, of: directory)
            if notice.hasPrefix("\(NoticeKind.invalidChange.rawValue): ") {
                text += "; \(Self.changes(invalidChanges)) \(invalidChanges == 1 ? "is" : "are") invalid "
                    + "(invalid-changes)"
            }
            let isNews = [NoticeKind.appliedAfterUpdate, .retired]
                .contains { notice.hasPrefix("\($0.rawValue): ") }
            let isUnsent = LogStore.isAboutUnsent(notice: notice)
            add("sync-notice", isNews || isUnsent ? .waits : .repair,
                isUnsent ? "Another device hasn't sent everything yet" : Self.short(notice: notice),
                text + ". " + todo("dismiss", "dismisses the notices"), isNews: isNews)
        }
        return problems
    }

    /// What has to be done so that an engine runs, to follow "sync isn't running".
    package func startAdvice(of directory: URL, for advice: SyncAdvice) -> String {
        func sentence(_ text: String) -> String {
            ". " + advice.adapted(text.capitalizedFirst, of: directory)
        }
        if let obstacle { return sentence(obstacle) }
        return advice.serviceStart + (placeWarning.map(sentence) ?? "")
    }

    /// The command that begins an entry of a graph, with the options that it needs then.
    package static func addCommand(_ directory: String, isBucketKnown: Bool) -> String {
        if isBucketKnown { return shellCommand("ge sync add", shellQuoted(directory)) }
        return "ge sync add \(shellQuoted(directory)) --endpoint <url> --bucket <bucket> "
            + "--prefix <prefix> (and --region if the bucket needs another one than auto)"
    }

    private static let fullDisk = "the disk with the graph is full; free some space, and syncing goes "
        + "on by itself (disk-full)"

    /// The engine can have recorded it all the same, since a small write can still succeed.
    private static func isAboutAFullDisk(_ error: String) -> Bool { error.contains("(disk-full") }

    /// Whether what the engine or a download failed with can end by itself, as the code at its end
    /// says: there is no connection, the object storage is overloaded or down, or the next sync goes
    /// on with what is left. A host that nobody knows is one of them, since a bad network gives it
    /// too. Others, such as a certificate that isn't trusted, need someone.
    public static func isPassing(_ error: String) -> Bool {
        if NotAllSent.isOne(error) { return true }
        if error.hasSuffix(ObjectStoreError.folderMissingCode) { return true }
        guard let code = error.firstMatch(of: /\((NSURLErrorDomain|HTTP) (-?\d+)(?:, ([^()]*))?\)$/),
            let number = Int(code.2)
        else { return false }
        return code.1 == "HTTP"
            ? passingStatuses.contains(number) || isAboutACutRequest(error)
            : passingCodes.contains { $0.rawValue == number }
    }

    /// Whether it is this device that isn't connected. A host that refuses is there.
    private static func isAboutTheConnection(_ error: String) -> Bool {
        guard let code = error.firstMatch(of: /\(NSURLErrorDomain (-\d+)\)$/) else { return false }
        return Int(code.1) != URLError.Code.cannotConnectToHost.rawValue
    }

    /// Whether the bucket answered that a request didn't arrive whole or in time.
    private static func isAboutACutRequest(_ error: String) -> Bool {
        guard let code = error.firstMatch(of: /\(HTTP (\d+)(?:, ([^()]*))?\)$/) else { return false }
        return code.1 == "408"
            || code.2.map { ObjectStoreError.codesOfACutRequest.contains(String($0)) } == true
    }

    private static let passingCodes: [URLError.Code] = [
        .timedOut, .cannotFindHost, .dnsLookupFailed, .cannotConnectToHost,
        .networkConnectionLost, .notConnectedToInternet, .internationalRoamingOff, .callIsActive, .dataNotAllowed,
    ]
    /// Request timeout, too many requests, and what a server answers that is in trouble.
    private static let passingStatuses: Set = [408, 429, 500, 502, 503, 504]

    private static func changes(_ number: Int, _ kind: String = "") -> String {
        (number == LogStore.mostUnsentCounted ? "at least " : "") + "\(number) "
            + (kind.isEmpty ? "" : "\(kind) ") + "change\(number == 1 ? "" : "s")"
    }

    // MARK: In short

    /// The most important of the problems, which comes first where there is only a little space.
    public static func first(of problems: [SyncProblem]) -> SyncProblem? {
        problems.first { $0.kind == .repair } ?? problems.first
    }

    /// What goes on, or else what is in its way.
    /// - Parameter problems: those of this state.
    public func line(_ problems: [SyncProblem], now: Date = .now) -> String {
        let problem = Self.first(of: problems.filter { !$0.isNews })
        if isRebuilding {
            return [problem?.short, "The graph is being rebuilt", "It is incomplete until this is done"]
                .compactMap(\.self).joined(separator: ". ")
        }
        guard isSynced else { return problem?.short ?? "Not synced" }
        if let problem {
            let rest = [unsynced, problem.code == "sync-error" ? retry(now) : nil].compactMap(\.self)
            if rest.isEmpty { return problem.short }
            let separator = rest.count > 1 || problem.short.contains(",") ? ". " : ", "
            return problem.short + separator + rest.joined(separator: ", ")
        }
        if work == nil, missing > 0 {
            return "The bucket lacks \(Self.changes(missing)) that this device holds"
        }
        let held = activity.held?.description
        if let work { return [work, held].compactMap(\.self).joined(separator: ". ") }
        // An older engine doesn't say when it looked.
        return (held ?? "Up to date" + (lastLook.map { ", \(Self.ago($0, now: now))" } ?? ""))
            + (activity.waiting.map {
                let end = activity.waitingForPower == nil ? "for Wi-Fi"
                    : activity.waitingForWiFi == nil
                    ? "until Low Power Mode is off or this device is plugged in"
                    : "until this device is on Wi-Fi, and plugged in or out of Low Power Mode"
                return ". \($0) file\($0 == 1 ? "" : "s")\(held == nil ? "" : " to download") "
                    + "\($0 == 1 ? "waits" : "wait") \(end)"
            } ?? "")
    }

    /// What is still to be done if no problem is in the way, without what waits for Wi-Fi. Nil if
    /// nothing is. The app's symbol goes by it too, so that it never says something else than the line.
    public var work: String? {
        if let history {
            return "Getting the graph" + (history.percent.map { ", \($0)% read" } ?? "")
        }
        let isHeld = repair == .sending && activity.held?.isRestOfRepair == true
            && activity.sending == nil
        if isRepairing, !isHeld {
            return ["Repairing the bucket", unsynced, activity.sending.map(Self.progress)]
                .compactMap(\.self).joined(separator: ", ")
        }
        if let unsent = unsentNow, unsent > 0 {
            return ["Sending \(Self.changes(unsent))", activity.sending.map(Self.progress)]
                .compactMap(\.self).joined(separator: ", ")
        }
        if let files = activity.sending { return "Sending files, \(Self.progress(files))" }
        if let files = activity.receiving { return "Receiving files, \(Self.progress(files))" }
        switch awaited {
        case .all: return "No other device has sent anything of this graph yet"
        case .beginning: return "Another device hasn't sent the beginning of this graph yet"
        case nil: break
        }
        return lastLook == nil && lastSynced == nil ? "Not synced yet" : nil
    }

    /// What the user can do about `awaited`, which ends by itself.
    public func whatIsAwaited(advice: SyncAdvice) -> String? {
        guard let awaited else { return nil }
        let there = advice == .ge ? "ge sync status on the device that sends them says"
            : "The sync settings of the device that sends them say"
        return (awaited == .all ? "If the graph isn't new, its" : "Its") + " files go first, which can take "
            + "long. \(there) when everything is sent. What is missing then appears here by itself"
    }

    /// Those that don't wait for Wi-Fi.
    private var unsentNow: Int? {
        guard let unsent, let held = activity.held else { return unsent }
        if held.changes >= unsent { return 0 }
        return unsent == LogStore.mostUnsentCounted ? unsent : unsent - held.changes
    }

    private var unsynced: String? {
        unsent.flatMap { $0 == 0 ? nil : Self.changes($0, "unsynced") }
    }

    /// Such as "120 of 800 MB", or "4 of 12 files" if they are small, or "4 of 12" if nobody knows how
    /// large they are.
    private static func progress(_ files: EngineActivity.Files) -> String {
        guard let size = files.size else { return "\(files.done) of \(files.all)" }
        return size.all < 1_000_000
            ? "\(files.done) of \(files.all) file\(files.all == 1 ? "" : "s")" : size.shown
    }

    private func retry(_ now: Date) -> String? {
        guard let time = activity.nextTry else { return nil }
        let wait = Double(time) / 1_000 - now.timeIntervalSince1970
        if wait <= 0 { return nil }
        let minutes = Int((wait / 60).rounded(.up))
        return minutes == 1 ? "retry within a minute"
            : minutes < 60 ? "retry in \(minutes) minutes" : "retry in an hour"
    }

    /// Such as "yesterday, 23:10".
    static func day(_ date: Date, now: Date, in timeZone: TimeZone) -> String {
        var calendar = Calendar(identifier: .gregorian)
        calendar.timeZone = timeZone
        let parts = date.shown(in: timeZone).split(separator: " ")
        let days = calendar.dateComponents(
            [.day], from: calendar.startOfDay(for: date), to: calendar.startOfDay(for: now)).day
        let day = days == 0 ? "today" : days == 1 ? "yesterday" : String(parts[0])
        return "\(day), \(parts[1])"
    }

    private static func short(notice: String) -> String {
        let kind = notice.prefix { $0 != ":" }
        return kind == NoticeKind.retired.rawValue ? "A device was retired" : String(kind).capitalizedFirst
    }

    /// Such as "5 minutes ago".
    public static func ago(_ date: Date, now: Date = .now) -> String {
        if now.timeIntervalSince(date) < 60 { return "just now" }
        let formatter = RelativeDateTimeFormatter()
        formatter.locale = Locale(identifier: "en_US")
        return formatter.localizedString(for: date, relativeTo: now)
    }
}

extension EngineActivity.Size {
    /// Both in the unit of the whole, such as "120 of 800 MB".
    public var shown: String {
        let (unit, name) = all >= 1_000_000_000 ? (1e9, "GB") : (1e6, "MB")
        let digits = Double(all) / unit < 10 ? 1 : 0
        func shown(_ bytes: Int64) -> String {
            (Double(bytes) / unit).formatted(
                .number.precision(.fractionLength(digits)).locale(Locale(identifier: "en_US")))
        }
        return "\(shown(done)) of \(shown(all)) \(name)"
    }
}

extension String {
    fileprivate var capitalizedFirst: String { prefix(1).uppercased() + dropFirst() }
}
