import Darwin
import Dispatch
import Foundation
import GraphStore
import Synchronization

/// Tells when a file is made, replaced, removed, or written in place.
final class FileWatch: Sendable {
    private typealias Source = any DispatchSourceFileSystemObject

    /// Not a global queue, for the reason in `DarwinNotification`.
    private let queue = DispatchSerialQueue(label: "FileWatch", qos: .utility)
    private let directory: Source
    /// Of the file that is there now. A file that replaces it needs a new one.
    private let file = Mutex<Source?>(nil)

    /// - Returns: an element after each change from now on. Changes that arrive while the
    ///   consumer is busy are one.
    static func changes(of url: URL) throws -> AsyncStream<Void> {
        let (stream, changed) = AsyncStream.makeStream(
            of: Void.self, bufferingPolicy: .bufferingNewest(1))
        let watch = try FileWatch(url) { changed.yield() }
        changed.onTermination = { _ in watch.cancel() }
        return stream
    }

    private init(_ url: URL, _ changed: @escaping @Sendable () -> Void) throws {
        // Its entry in the directory changes if the file is another one.
        directory = try Self.source(url.deletingLastPathComponent(), .write, queue)
        directory.setEventHandler { [weak self] in
            self?.watchFile(url, changed)
            changed()
        }
        watchFile(url, changed)
        directory.activate()
    }

    private func watchFile(_ url: URL, _ changed: @escaping @Sendable () -> Void) {
        let new = try? Self.source(url, [.write, .extend], queue)
        new?.setEventHandler(handler: changed)
        new?.activate()
        file.withLock {
            $0?.cancel()
            $0 = new
        }
    }

    private func cancel() {
        directory.cancel()
        file.withLock { $0?.cancel() }
    }

    private static func source(
        _ url: URL, _ events: DispatchSource.FileSystemEvent, _ queue: DispatchQueue
    ) throws -> Source {
        let fd = open(url.path, O_EVTONLY | O_CLOEXEC)
        guard fd >= 0 else { throw GraphStoreError.fileSystem(path: url.path, errno: errno) }
        let source = DispatchSource.makeFileSystemObjectSource(
            fileDescriptor: fd, eventMask: events, queue: queue)
        source.setCancelHandler { close(fd) }
        return source
    }
}
