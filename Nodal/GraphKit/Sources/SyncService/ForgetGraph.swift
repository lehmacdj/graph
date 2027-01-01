import Darwin
import Foundation
import GraphLogStore
import GraphStore
import GraphSync

extension ServiceContext {
    /// Removes what the configuration has for a graph whose folder is gone, so that the service and the
    /// status say nothing of it any more. Nothing else is deleted: the folder can be on a drive that
    /// isn't connected, with edits that were never sent.
    /// - Parameter path: as `realPath` has it.
    /// - Parameter isAgreed: whether a move or a merge that waits may be forgotten too.
    public func forget(_ path: String, isAgreed: Bool = false) async throws {
        var agreed: String?
        while true {
            let waiting = try configuration.load().checkForgettable(path)
            if let waiting, waiting != agreed {
                try await requireYes(
                    """
                    The configuration of \(path) asks for \(waiting), which hasn't been done. If the folder \
                    was moved, run ge sync add with its new path first, which says how to go on there. \
                    Otherwise the graph goes on with the place that it was to leave.
                    """, "Forget it anyway? [y/N] ", isAgreed: isAgreed)
            }
            agreed = waiting
            // Another program can have asked for something else meanwhile, or the folder can be back.
            let (isDone, entry) = try configuration.change { [agreed] configuration in
                guard try configuration.checkForgettable(path) == agreed else {
                    return (false, GraphConfiguration?.none)
                }
                let entry = configuration.graph(directory: path)
                configuration.remove(path)
                return (true, entry)
            }
            if isDone { return output(Self.forgotten(path, entry)) }
        }
    }

    private static func forgotten(_ path: String, _ entry: GraphConfiguration?) -> String {
        // The graph's own database names the rest of its place, but no region.
        let options = entry.flatMap { $0.region == "auto" ? nil : $0.remote.arguments }
        let add = shellCommand(
            (["ge sync add", shellQuoted(path)] + [options].compactMap(\.self)).joined(separator: " "))
        let graph = entry.map { " (graph \($0.graphID.hex), which syncs with \($0.remote.remote))" } ?? ""
        return """
            The sync configuration doesn't name \(path)\(graph) any more. Nothing in the bucket was \
            changed, and the graph's key and the bucket's credentials stay. Unless this device was \
            retired, the others go on showing it until one of them retires it.
            If the folder was only moved, or its drive isn't connected, what wasn't sent is still in it. \
            Once it is back at \(path), \(add) syncs it again and sends that. If it is somewhere else \
            now, give that path instead
            """
    }
}

extension ServiceConfiguration {
    /// Throws unless there is an entry for the directory, and nothing at its path.
    /// - Returns: the move or the merge that the entry asks for, if there is one.
    fileprivate func checkForgettable(_ path: String) throws -> String? {
        let entry = graph(directory: path), unreadable = unreadable(directory: path)
        guard entry != nil || unreadable != nil else { throw ServiceError.nothingToForget(path) }
        var status = stat()
        if lstat(path, &status) == 0 {
            throw ServiceError.directoryStillThere(path, entry, holdsGraph: try holdsGraph(path))
        }
        guard [ENOENT, ENOTDIR].contains(errno) else {
            throw GraphStoreError.fileSystem(path: path, errno: errno)
        }
        return entry?.origin?.what ?? (unreadable?.hasOrigin == true ? "a move or a merge" : nil)
    }

    private func holdsGraph(_ path: String) throws -> Bool {
        if (try? LogStore.isFree(URL(filePath: path, directoryHint: .isDirectory))) == true { return false }
        do {
            try checkGraph(at: path)
            return true
        } catch ServiceError.notASQLiteGraph {
            return false
        }
    }
}
