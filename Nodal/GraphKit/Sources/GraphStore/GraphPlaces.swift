import Foundation

/// The places that aren't for SQLite graphs, or not good ones
/// (docs/storage-sync-next/local-database.md and processes-on-one-device.md). `ge` has the same
/// rules and texts (DAL/Log/Places.hs).
public struct GraphPlaces: Sendable {
    private let home: String
    private let isLocal: @Sendable (String) -> Bool?

    /// Tests give others.
    /// - Parameter isLocal: whether what is at a path is on a disk of this device. Nil if
    ///   nothing is there.
    public init(
        home: URL = .homeDirectory, isLocal: @escaping @Sendable (String) -> Bool? = onLocalDisk
    ) {
        self.home = home.path
        self.isLocal = isLocal
    }

    /// Throws if a graph would be in iCloud Drive or on a network drive, by whatever name.
    /// Nothing has to be at the directory yet.
    public func check(_ directory: URL) throws(GraphStoreError) {
        if isWithin("Library/Mobile Documents", directory) { throw .inICloudDrive(directory) }
        if isOnNetworkDrive(directory) { throw .onNetworkDrive(directory) }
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

    /// What isn't there yet will be on the disk of the directory that it is made in.
    private func isOnNetworkDrive(_ directory: URL) -> Bool {
        var path = realPath(directory.path)
        while path != "/" {
            if let isLocal = isLocal(path) { return !isLocal }
            path = (path as NSString).deletingLastPathComponent
        }
        return false
    }

    public static let onLocalDisk: @Sendable (String) -> Bool? = { path in
        var volume = statfs()
        guard statfs(path, &volume) == 0 else { return nil }
        return volume.f_flags & UInt32(MNT_LOCAL) != 0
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
