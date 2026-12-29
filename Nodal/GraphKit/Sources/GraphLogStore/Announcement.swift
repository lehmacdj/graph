import Darwin
import Foundation

/// A `flock` on a file in the graph's directory, by which a program tells the others what it
/// does (docs/storage-sync-next/writing-and-applying-changes.md, Waiting writers). Nobody
/// waits for the lock itself, since a program that was stopped can hold it for good: whoever
/// waits for the database looks again between its tries. The kernel lets the lock go when its
/// holder ends, also in a crash. Dropping this lets it go.
final class Announcement: Sendable {
    enum Kind: String {
        /// Of a long write transaction, which holds the lock exclusively, so that waiting
        /// writers don't give up.
        case longWrite = "long-write.lock"
        /// Of a person's edits that wait for the database, which share the lock, so that the
        /// engine lets them write before it stores more changes. SQLite's waiting writers have
        /// no queue: they sleep between their tries, so one can miss each moment between two
        /// transactions.
        case waitingEdit = "waiting-edit.lock"

        func path(in directory: URL) -> String { directory.appending(path: rawValue).path }
    }

    private let fd: Int32

    /// Nil if the file can't be made, or while somebody looks at it, which takes an instant.
    /// What was to be announced goes on without it.
    init?(_ kind: Kind, in directory: URL) {
        // Reading is enough for a lock, also of a file that this user can't write.
        let file = open(kind.path(in: directory), O_RDONLY | O_CREAT | O_CLOEXEC, 0o644)
        guard file >= 0 else { return nil }
        guard Self.lock(file, kind == .longWrite ? LOCK_EX : LOCK_SH) else {
            Darwin.close(file)
            return nil
        }
        fd = file
    }

    deinit { Self.close(fd) }

    /// Closing alone doesn't always let the lock go: a process that is just being started has a
    /// copy of the descriptor for a moment.
    private static func close(_ fd: Int32) {
        flock(fd, LOCK_UN)
        Darwin.close(fd)
    }

    /// Whether somebody announces this now.
    static func isMade(_ kind: Kind, in directory: URL) -> Bool {
        let fd = open(kind.path(in: directory), O_RDONLY | O_CLOEXEC)
        guard fd >= 0 else { return false }
        defer { Self.close(fd) }
        return !lock(fd, kind == .longWrite ? LOCK_SH : LOCK_EX) && errno == EWOULDBLOCK
    }

    /// Whether it got the lock, without waiting for it.
    private static func lock(_ fd: Int32, _ operation: Int32) -> Bool {
        while flock(fd, operation | LOCK_NB) != 0 {
            if errno != EINTR { return false }
        }
        return true
    }
}
