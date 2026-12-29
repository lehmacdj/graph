import Darwin
import Foundation
import GraphStore

/// A JSON file that several programs change. Each change is made of what the file holds
/// at that moment, and is on stable storage when `change` returns.
struct LockedFile<Content: Codable & Equatable & Sendable>: Sendable {
    var url: URL
    /// What a missing file stands for.
    var empty: Content
    /// Its permissions.
    var mode: mode_t = 0o644
    /// For the decoder.
    var userInfo: [CodingUserInfoKey: any Sendable] = [:]
    /// Called when a change has waited a second for another program's.
    var onWait: @Sendable () -> Void = {}
    /// Flushes files and directories.
    var flushFiles: @Sendable ([URL]) throws -> Void = { try DurableFile.flush($0) }

    private var directory: URL { url.deletingLastPathComponent() }
    private var lockURL: URL { directory.appending(path: ".\(url.lastPathComponent).lock") }
    /// Where a change is written before it replaces the file. It can hold secrets, and a
    /// program that was killed leaves it.
    private var temporary: URL { directory.appending(path: ".\(url.lastPathComponent).new") }

    func load() throws -> Content {
        if access(temporary.path, F_OK) == 0, let lock = try LocalFileLock(lockURL, waits: false) {
            withExtendedLifetime(lock) { _ = unlink(temporary.path) }
        }
        return try read()
    }

    private func read() throws -> Content {
        do {
            let decoder = JSONDecoder()
            decoder.userInfo = userInfo
            decoder.dateDecodingStrategy = .custom {
                let value = try $0.singleValueContainer()
                guard let time = strictTime(try value.decode(String.self)) else {
                    throw DecodingError.dataCorruptedError(
                        in: value, debugDescription: "This is no time in ISO 8601")
                }
                return time
            }
            return try decoder.decode(Content.self, from: Data(contentsOf: url))
        } catch let error as CocoaError where error.code == .fileReadNoSuchFile {
            return empty
        } catch {
            throw ServiceError.file(path: url.path, reason: describe(error))
        }
    }

    @discardableResult
    func change<T>(_ body: (inout Content) throws -> T) throws -> T {
        let lock = try lock()
        defer { withExtendedLifetime(lock) {} }
        let old = try read()
        var new = old
        let result = try body(&new)
        if new != old { try write(new) }
        return result
    }

    /// The same for what takes a while. Other programs wait to change the file. So `body`
    /// may not wait for a graph's engine lock, whose holder can be one of them. Its own wait ends
    /// if the task is cancelled.
    /// - Parameter next: what comes after the change, but before any other program's.
    func change<T, U>(
        _ body: (inout Content) async throws -> T, then next: (T) async throws -> U
    ) async throws -> U {
        let lock = try await waitForLock()
        defer { withExtendedLifetime(lock) {} }
        let old = try read()
        var new = old
        let result = try await body(&new)
        if new != old { try write(new) }
        return try await next(result)
    }

    private func lock() throws -> LocalFileLock {
        if let lock = try takeLock() { return lock }
        let notice = noticeOfWait()
        defer { notice.cancel() }
        guard let lock = try takeLock(waits: true) else { throw POSIXError(.EWOULDBLOCK) }
        return lock
    }

    /// The same without a thread that others need: the lock's holder can be a task of this
    /// program that waits for a bucket.
    private func waitForLock() async throws -> LocalFileLock {
        if let lock = try takeLock() { return lock }
        let notice = noticeOfWait()
        defer { notice.cancel() }
        while true {
            try await EngineLock.waitUntilFree(lockURL)
            if let lock = try takeLock() { return lock }
        }
    }

    /// Nil if another program holds it, and this doesn't wait.
    private func takeLock(waits: Bool = false) throws -> LocalFileLock? {
        try readable {
            try FileManager.default.createDirectory(
                at: directory, withIntermediateDirectories: true)
            guard let lock = try LocalFileLock(lockURL, waits: waits) else { return nil }
            _ = unlink(temporary.path)
            return lock
        }
    }

    private func noticeOfWait() -> DispatchWorkItem {
        let notice = DispatchWorkItem(block: onWait)
        // Not a global queue, for the reason in `DarwinNotification`. It has the queue
        // to itself, since showing the notice can take long.
        DispatchSerialQueue(label: "LockedFile").asyncAfter(deadline: .now() + 1, execute: notice)
        return notice
    }

    private func write(_ content: Content) throws {
        try readable {
            let encoder = JSONEncoder()
            encoder.dateEncodingStrategy = .iso8601
            encoder.outputFormatting = [.prettyPrinted, .sortedKeys, .withoutEscapingSlashes]
            try DurableFile.write(
                try encoder.encode(content), via: temporary, to: url,
                flushing: [directory, directory.deletingLastPathComponent()], mode: mode)
        }
    }

    /// Makes sure that what the file holds is on stable storage. Whoever wrote it may not have
    /// done that, such as an editor.
    func flush() throws {
        try readable { try flushFiles([url, directory]) }
    }

    /// Runs `body`, and names the file in its errors.
    private func readable<T>(_ body: () throws -> T) throws -> T {
        do {
            return try body()
        } catch {
            throw ServiceError.file(path: url.path, reason: describe(error))
        }
    }
}

/// A time such as 2027-01-15T08:00:00Z, also with a fraction of a second or an offset such as +01:00
/// in place of the Z. Nothing else, so that `ge`, which reads the file too, takes the same ones
/// (`timeOf` in DAL/Log/ServiceConfiguration.hs). Foundation takes many others.
func strictTime(_ text: String) -> Date? {
    let form = /([0-9]{4})-([0-9]{2})-([0-9]{2})T([0-9]{2}):([0-9]{2}):([0-9]{2})(\.[0-9]+)?(?:Z|([+-])([0-9]{2}):([0-9]{2}))/
        .matchingSemantics(.unicodeScalar)
    guard let parts = text.wholeMatch(of: form)?.output else { return nil }
    let numbers = [parts.1, parts.2, parts.3, parts.4, parts.5, parts.6].map { Int($0)! }
    let offset = (hours: parts.9.map { Int($0)! } ?? 0, minutes: parts.10.map { Int($0)! } ?? 0)
    var calendar = Calendar(identifier: .gregorian)
    calendar.timeZone = .gmt
    let day = DateComponents(calendar: calendar, year: numbers[0], month: numbers[1], day: numbers[2])
    guard day.isValidDate, let start = day.date, numbers[3] < 24, numbers[4] < 60, numbers[5] < 60,
        offset.hours < 24, offset.minutes < 60
    else { return nil }
    let time = Double(numbers[3] * 3_600 + numbers[4] * 60 + numbers[5])
        + (parts.7.flatMap { Double("0\($0)") } ?? 0)
    let ahead = Double(offset.hours * 3_600 + offset.minutes * 60) * (parts.8 == "-" ? -1 : 1)
    return start + time - ahead
}

/// An exclusive `flock`, held as long as this exists. The file stays, since a program
/// may be waiting for it.
private final class LocalFileLock: Sendable {
    private let fd: Int32

    /// Nil if another program holds it, and this doesn't wait.
    init?(_ url: URL, waits: Bool) throws {
        fd = open(url.path, O_RDWR | O_CREAT | O_CLOEXEC, 0o600)
        guard fd >= 0 else { throw GraphStoreError.fileSystem(path: url.path, errno: errno) }
        while flock(fd, waits ? LOCK_EX : LOCK_EX | LOCK_NB) != 0 {
            if errno == EINTR { continue }
            let code = errno
            // Closed by `deinit`.
            if code == EWOULDBLOCK { return nil }
            throw GraphStoreError.fileSystem(path: url.path, errno: code)
        }
    }

    deinit {
        guard fd >= 0 else { return }
        // Closing alone may leave it to a process that is just being started.
        flock(fd, LOCK_UN)
        close(fd)
    }
}
