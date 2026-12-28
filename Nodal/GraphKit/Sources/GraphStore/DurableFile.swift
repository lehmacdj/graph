import Darwin
import Foundation

/// Files that are complete on stable storage before anything refers to them.
public enum DurableFile {
    /// Writes `content` to a new file at `temporary`, flushes it to stable
    /// storage (`F_FULLFSYNC`: on Apple platforms plain `fsync` does not reach
    /// it), renames it to `destination`, and flushes `directories` (the
    /// destination's, and its parent's if that was just created) so that the
    /// rename is durable too.
    public static func write(
        _ content: Data, via temporary: URL, to destination: URL, flushing directories: [URL],
        mode: mode_t = 0o644
    ) throws(GraphStoreError) {
        let fd = open(temporary.path, O_WRONLY | O_CREAT | O_EXCL | O_CLOEXEC, mode)
        guard fd >= 0 else { throw .fileSystem(path: temporary.path, errno: errno) }
        var failure: Int32?
        content.withUnsafeBytes { buffer in
            var offset = 0
            while offset < buffer.count {
                let n = Darwin.write(fd, buffer.baseAddress! + offset, buffer.count - offset)
                if n < 0 {
                    if errno == EINTR { continue }
                    failure = errno
                    return
                }
                offset += n
            }
        }
        if failure == nil && fcntl(fd, F_FULLFSYNC) != 0 && fsync(fd) != 0 { failure = errno }
        close(fd)
        if let failure {
            unlink(temporary.path)
            throw .fileSystem(path: temporary.path, errno: failure)
        }
        guard rename(temporary.path, destination.path) == 0 else {
            let code = errno
            unlink(temporary.path)
            throw .fileSystem(path: destination.path, errno: code)
        }
        for directory in directories { try? flush([directory]) }
    }

    /// Flushes files and directories that exist, whoever wrote them.
    public static func flush(_ paths: [URL]) throws(GraphStoreError) {
        for path in paths {
            let fd = open(path.path, O_RDONLY | O_CLOEXEC)
            guard fd >= 0 else { throw .fileSystem(path: path.path, errno: errno) }
            let failure = fcntl(fd, F_FULLFSYNC) != 0 && fsync(fd) != 0 ? errno : nil
            close(fd)
            if let failure { throw .fileSystem(path: path.path, errno: failure) }
        }
    }
}
