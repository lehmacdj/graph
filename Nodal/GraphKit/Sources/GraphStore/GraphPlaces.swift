import Foundation

/// The places that aren't for SQLite graphs, or not good ones
/// (docs/storage-sync-next/local-database.md and processes-on-one-device.md). `ge` has the same
/// rules and texts (DAL/Log/Places.hs).
public struct GraphPlaces: Sendable {
    private let home: String

    /// - Parameter home: tests give another one.
    public init(home: URL = .homeDirectory) { self.home = home.path }

    /// Throws if a graph would be in iCloud Drive, by whatever name. Nothing has to be at the
    /// directory yet.
    public func checkNotInICloudDrive(_ directory: URL) throws(GraphStoreError) {
        if isWithin("Library/Mobile Documents", directory) { throw .inICloudDrive(directory) }
    }

    /// What to warn of if macOS may sync a graph in this directory with iCloud, or the sync
    /// service may not reach it.
    public func warning(for directory: URL) -> String? {
        if ["Documents", "Desktop"].contains(where: { isWithin($0, directory) }) {
            return Self.warning(for: directory, maySyncWithICloud: true)
        }
        return isWithin("Downloads", directory)
            ? Self.warning(for: directory, maySyncWithICloud: false) : nil
    }

    static func warning(for directory: URL, maySyncWithICloud: Bool) -> String {
        directory.path
            + (maySyncWithICloud
                ? " is in Documents or on the Desktop, which macOS may sync with iCloud. That can "
                    + "damage the graph's database. macOS also protects these folders from background "
                    + "programs, so the sync service may get no access to the graph."
                : " is in a folder that macOS protects from background programs, so the sync service "
                    + "may get no access to it.")
            + " Keep graphs elsewhere, such as in ~/Graphs (protected-folder)"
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
