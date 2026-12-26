import Foundation

/// The directory of this run's tests, which is removed when the run ends.
private let directoryOfTheRun: URL = {
    atexit { try? FileManager.default.removeItem(at: directoryOfTheRun) }
    return FileManager.default.temporaryDirectory
        .appending(path: "GraphKitTests-\(UUID().uuidString)")
}()

/// A fresh directory under the system temporary directory.
func temporaryGraphDirectory(_ name: String = "graph") -> URL {
    directoryOfTheRun.appending(path: UUID().uuidString).appending(path: name)
}
