import Foundation

/// A fresh directory under the system temporary directory. Test directories
/// are left for the system to clean up.
func temporaryGraphDirectory(_ name: String = "graph") -> URL {
    FileManager.default.temporaryDirectory
        .appending(path: "GraphKitTests-\(UUID().uuidString)")
        .appending(path: name)
}
