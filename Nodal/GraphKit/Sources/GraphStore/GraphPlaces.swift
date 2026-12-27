import Foundation

/// The places that aren't for SQLite graphs, or not good ones
/// (docs/storage-sync-next/local-database.md and processes-on-one-device.md). `ge` has the same
/// rule and text for iCloud Drive (DAL/Log/Places.hs).
public struct GraphPlaces: Sendable {
    private let home: String

    /// - Parameter home: tests give another one.
    public init(home: URL = .homeDirectory) { self.home = home.path }

    /// Throws if a graph would be in iCloud Drive, by whatever name. Nothing has to be at the
    /// directory yet.
    public func checkNotInICloudDrive(_ directory: URL) throws(GraphStoreError) {
        if isWithin("Library/Mobile Documents", directory) { throw .inICloudDrive(directory) }
    }

    /// What to warn of if the sync service may not reach a graph in this directory.
    public func warning(for directory: URL) -> String? {
        guard ["Documents", "Desktop", "Downloads"].contains(where: { isWithin($0, directory) })
        else { return nil }
        return "\(directory.path) is in a folder that macOS protects from background programs, so the "
            + "sync service may get no access to it. Keep graphs elsewhere, such as in ~/Graphs "
            + "(protected-folder)"
    }

    /// Whether the directory is this folder of the home directory or somewhere in it, by what
    /// they are and not by their names.
    private func isWithin(_ folder: String, _ directory: URL) -> Bool {
        guard let folder = FileID("\(home)/\(folder)") else { return false }
        var path = realPath(directory.path)
        while FileID(path) != folder {
            if path == "/" { return false }
            path = (path as NSString).deletingLastPathComponent
        }
        return true
    }
}
