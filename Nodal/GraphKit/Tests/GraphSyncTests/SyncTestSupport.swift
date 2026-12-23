import Foundation

func temporaryGraphDirectory(_ name: String = "graph") -> URL {
    FileManager.default.temporaryDirectory
        .appending(path: "GraphSyncTests-\(UUID().uuidString)")
        .appending(path: name)
}
