//
//  Broadcast.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/23/26.
//

import Foundation

/// Identifies a file's content as of a check: a replaced file (a new file renamed into
/// place) or a file changed in place has another identity.
struct FileIdentity: Equatable {
    let inode: UInt64
    let size: Int64
    let modified: timespec

    init?(_ url: URL) {
        var info = stat()
        guard stat(url.path, &info) == 0 else { return nil }
        inode = UInt64(info.st_ino)
        size = Int64(info.st_size)
        modified = info.st_mtimespec
    }

    static func == (lhs: FileIdentity, rhs: FileIdentity) -> Bool {
        lhs.inode == rhs.inode && lhs.size == rhs.size
            && lhs.modified.tv_sec == rhs.modified.tv_sec && lhs.modified.tv_nsec == rhs.modified.tv_nsec
    }
}

/// A value and the streams that follow it: a new stream gets the latest value first, unless it is the only
/// one, since the value may not be kept up to date while nobody follows it.
final class Broadcast<Element: Equatable & Sendable> {
    private var continuations = [UUID: AsyncThrowingStream<Element, any Error>.Continuation]()
    private(set) var latest: Element?

    var isEmpty: Bool { continuations.isEmpty }

    func add(_ continuation: AsyncThrowingStream<Element, any Error>.Continuation) -> UUID {
        let id = UUID()
        if isEmpty { latest = nil }
        continuations[id] = continuation
        if let latest {
            continuation.yield(latest)
        }
        return id
    }

    func remove(_ id: UUID) {
        continuations[id] = nil
    }

    func publish(_ value: Element) {
        guard value != latest else { return }
        latest = value
        for continuation in continuations.values {
            continuation.yield(value)
        }
    }

    /// Ends the streams if they have no value yet. Otherwise they keep the latest until the next.
    func fail(_ error: any Error) {
        guard latest == nil else { return }
        for continuation in continuations.values {
            continuation.finish(throwing: error)
        }
        continuations = [:]
    }
}
