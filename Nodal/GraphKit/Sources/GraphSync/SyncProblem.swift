import Foundation
import GraphLogStore

/// For whom a text says what to do about a problem.
public enum SyncAdvice: Sendable, Equatable {
    /// A user of a Mac, for whom it names commands of `ge`.
    case ge
    /// A user of the iOS app, which can't do yet what the commands do.
    case app
}

/// Something that keeps a graph from syncing as it should. `ge` has the same cases and words for
/// its warnings (DAL/Log/SyncWarnings.hs), and shared/sync-problems.json checks both.
public struct SyncProblem: Sendable, Equatable {
    public enum Kind: String, Sendable {
        /// Someone has to repair it.
        case repair
        /// It can end by itself.
        case waits
        /// The user has to let the graph sync.
        case notSyncing
    }

    public var code: String
    public var kind: Kind
    /// What is wrong, and what to do about it, with the code at the end.
    public var text: String
}

extension GraphSyncState {
    /// The first one is the most important.
    public func problems(
        of directory: URL, advice: SyncAdvice, timeZone: TimeZone = .current
    ) -> [SyncProblem] {
        var problems: [SyncProblem] = []
        func add(_ code: String, _ kind: SyncProblem.Kind, _ text: String) {
            problems.append(SyncProblem(code: code, kind: kind, text: "\(text) (\(code))"))
        }
        func todo(_ command: String, _ does: String, app: String) -> String {
            switch advice {
            case .ge: "`ge sync \(command) \(shellQuoted(directory.path))` \(does)"
            case .app: app
            }
        }
        let merging = {
            add("merge-pending", .repair, "a merge of this graph into another one was begun and isn't "
                + "finished; "
                + todo("resume", "goes on with it", app: "the app goes on with it when it starts again"))
        }
        guard isSynced else {
            if isMerging { merging() }
            return problems
        }
        let waiting = unsent.map { "; \(Self.changes($0)) \($0 == 1 ? "waits" : "wait") to be sent" } ?? ""
        if isRunning {
        } else if isRetired {
            add("device-retired", .repair, "this device is retired from the graph, so changes made "
                + "here reach no other device; "
                + todo("rejoin", "makes it a new device", app: "the app can't make it a new device yet"))
        } else if isMerging {
            merging()
        } else if let pausedSince {
            add("graph-paused", .notSyncing, "syncing this graph is paused since "
                + "\(pausedSince.shown(in: timeZone))\(waiting). "
                + todo("resume", "starts it again", app: "The app can't resume it yet"))
        } else if let mark = recoveries.first {
            let kind = mark.kind.rawValue
            add("recovery-unfinished", .notSyncing, "syncing this graph waits for the end of a \(kind) "
                + "that began on \(mark.since.shown(in: timeZone))\(waiting). If the \(kind) was "
                + "interrupted, "
                + todo("resume", "starts syncing again", app: "the app ends it when it starts again"))
        } else if !isConfigured {
            add("not-configured", .notSyncing, "this graph is synced, but syncing isn't set up for it "
                + "on this device\(waiting). "
                + todo("add", "configures it", app: "The app can't set it up yet"))
        } else {
            add("sync-service-not-running", .waits, "nothing syncs this graph now\(waiting)"
                + todo("status", "says more", app: "").prefixed(". "))
        }
        if let offset = clockOffset, SyncStatus.isClockWrong(by: offset) {
            add("clock-offset", .repair, "this device's clock is \(offset.magnitude / 1_000) s "
                + "\(offset > 0 ? "ahead of" : "behind") the object storage's, so edits made here will "
                + "show a wrong time")
        }
        if let lastError {
            // What the engine records names commands of `ge`, also on iOS.
            let isForGe = advice == .app && lastError.contains("ge sync ")
            add("sync-error", Self.isPassing(lastError) ? .waits : .repair,
                "syncing the graph failed: \(lastError)"
                    + (isForGe ? "; what ge does there, the app can't do yet" : ""))
        }
        for notice in notices {
            var text = notice
            if notice.hasPrefix("\(NoticeKind.invalidChange.rawValue): ") {
                text += "; \(Self.changes(invalidChanges)) \(invalidChanges == 1 ? "is" : "are") invalid "
                    + "(invalid-changes)"
            }
            let isNews = [NoticeKind.appliedAfterUpdate, .retired]
                .contains { notice.hasPrefix("\($0.rawValue): ") }
            add("sync-notice", isNews ? .waits : .repair, text + ". "
                + todo("dismiss", "dismisses the notices", app: "The app can't dismiss notices yet"))
        }
        return problems
    }

    /// Whether what the engine or a download failed with can end by itself, as without a connection.
    public static func isPassing(_ error: String) -> Bool { error.contains("(NSURLErrorDomain ") }

    private static func changes(_ number: Int) -> String {
        (number == LogStore.mostUnsentCounted ? "at least " : "") + "\(number) change\(number == 1 ? "" : "s")"
    }

    // MARK: In short

    /// When this device last synced, and what waits, such as "Synced 5 minutes ago, 2 changes to
    /// send".
    public func summary(now: Date = .now) -> String {
        let synced = lastSynced.map { "Synced \(Self.ago($0, now: now))" } ?? "Not synced yet"
        guard let unsent, unsent > 0 else { return synced }
        return "\(synced), \(Self.changes(unsent)) to send"
    }

    /// Such as "5 minutes ago".
    public static func ago(_ date: Date, now: Date = .now) -> String {
        if now.timeIntervalSince(date) < 60 { return "just now" }
        let formatter = RelativeDateTimeFormatter()
        formatter.locale = Locale(identifier: "en_US")
        return formatter.localizedString(for: date, relativeTo: now)
    }
}

extension String {
    fileprivate func prefixed(_ prefix: String) -> String { isEmpty ? "" : prefix + self }
}

/// A word as a shell takes it, in quotes if it needs any.
package func shellQuoted(_ word: String) -> String {
    let safe = CharacterSet(
        charactersIn: "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_./:=@%+,")
    if !word.isEmpty, word.unicodeScalars.allSatisfy(safe.contains) { return word }
    return "'" + word.replacingOccurrences(of: "'", with: "'\\''") + "'"
}
