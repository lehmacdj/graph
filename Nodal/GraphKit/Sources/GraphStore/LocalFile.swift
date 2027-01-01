import Darwin
import Foundation

/// A file that is read or written piece by piece. Its errors name the file and
/// keep the reason that the system gave, which `FileManager` and `FileHandle`
/// don't.
package final class LocalFile: Sendable {
    package let path: String
    private let fd: Int32

    /// `flags` as for `open`, such as `O_RDONLY`.
    package init(_ path: String, _ flags: Int32) throws(GraphStoreError) {
        self.path = path
        fd = open(path, flags | O_CLOEXEC, 0o644)
        guard fd >= 0 else { throw .fileSystem(path: path, errno: errno) }
    }

    deinit { close(fd) }

    package func size() throws(GraphStoreError) -> Int {
        var status = stat()
        guard fstat(fd, &status) == 0 else { throw failure() }
        return Int(status.st_size)
    }

    /// The next 1 to `count` bytes, and none at the end.
    package func read(upTo count: Int) throws(GraphStoreError) -> Data {
        try read(count) { Darwin.read(self.fd, $0, $1) }
    }

    /// 1 to `count` bytes from `offset` on, and none at the end.
    package func read(upTo count: Int, at offset: Int) throws(GraphStoreError) -> Data {
        try read(count) { pread(self.fd, $0, $1, off_t(offset)) }
    }

    private func read(
        _ count: Int, _ call: (UnsafeMutableRawPointer?, Int) -> Int
    ) throws(GraphStoreError) -> Data {
        var piece = Data(count: count)
        while true {
            let done = piece.withUnsafeMutableBytes { call($0.baseAddress, $0.count) }
            if done >= 0 { return piece.prefix(done) }
            guard errno == EINTR else { throw failure() }
        }
    }

    package func write(_ piece: Data) throws(GraphStoreError) {
        var offset = 0
        while offset < piece.count {
            let done = piece.withUnsafeBytes {
                Darwin.write(fd, $0.baseAddress! + offset, $0.count - offset)
            }
            if done >= 0 {
                offset += done
            } else if errno != EINTR {
                throw failure()
            }
        }
    }

    /// Where the next `write` and `read(upTo:)` begin.
    package func seek(to offset: Int) throws(GraphStoreError) {
        guard lseek(fd, off_t(offset), SEEK_SET) >= 0 else { throw failure() }
    }

    /// Whether the path still leads to this file.
    package func isAt(_ path: String) -> Bool {
        var (own, other) = (stat(), stat())
        return fstat(fd, &own) == 0 && lstat(path, &other) == 0
            && (own.st_dev, own.st_ino) == (other.st_dev, other.st_ino)
    }

    /// Cuts the file, or fills it up with zeros.
    package func setLength(_ length: Int) throws(GraphStoreError) {
        guard ftruncate(fd, off_t(length)) == 0 else { throw failure() }
    }

    /// Waits until the file is on stable storage: `F_FULLFSYNC`, since plain
    /// `fsync` doesn't reach it on Apple platforms; some file systems have only
    /// that.
    package func flush() throws(GraphStoreError) {
        guard fcntl(fd, F_FULLFSYNC) == 0 || fsync(fd) == 0 else { throw failure() }
    }

    /// Hands the file to the drive. The next `flush` of any file there makes this one durable too.
    package func sync() throws(GraphStoreError) {
        guard fsync(fd) == 0 else { throw failure() }
    }

    private func failure() -> GraphStoreError { .fileSystem(path: path, errno: errno) }
}

/// Which file or directory is at a path, whatever its name.
package struct FileID: Hashable {
    private let device: dev_t
    private let file: ino_t

    /// Nil if nothing is there.
    package init?(_ path: String) {
        var status = stat()
        guard stat(path, &status) == 0 else { return nil }
        (device, file) = (status.st_dev, status.st_ino)
    }

    package func isOnVolume(of other: FileID) -> Bool { device == other.device }
}

/// An absolute path with symbolic links, `.` and `..` resolved, and spelled as the file
/// system has it. Names of what isn't there yet stay as they are given.
package func realPath(_ path: String) -> String {
    (path as NSString).pathComponents.reduce("/") { place, name in
        switch name {
        case "/", ".": return place
        case "..": return (place as NSString).deletingLastPathComponent
        default:
            let next = (place as NSString).appendingPathComponent(name)
            guard let found = realpath(next, nil) else { return next }
            defer { free(found) }
            return String(cString: found)
        }
    }
}
