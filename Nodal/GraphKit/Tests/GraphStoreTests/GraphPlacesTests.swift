import Foundation
import Testing

@testable import GraphStore

@Suite struct GraphPlacesTests {
    let home = FileManager.default.temporaryDirectory
        .appending(path: "GraphPlacesTests-\(UUID().uuidString)", directoryHint: .isDirectory)

    private func make(_ path: String) throws {
        try FileManager.default.createDirectory(
            at: home.appending(path: path), withIntermediateDirectories: true)
    }

    private func link(_ path: String, to target: String) throws {
        try FileManager.default.createSymbolicLink(
            at: home.appending(path: path), withDestinationURL: home.appending(path: target))
    }

    /// `ge` is checked against the same text (DAL/Log/PlacesSpec.hs).
    @Test func sharedText() throws {
        let root = URL(filePath: #filePath).appending(path: "../../../../../shared").standardized
        let texts = try JSONDecoder().decode(
            [String: String].self, from: Data(contentsOf: root.appending(path: "graph-places.json")))
        let directory = URL(filePath: try #require(texts["directory"]))
        #expect(GraphStoreError.inICloudDrive(directory).description == texts["target-in-icloud"])
        #expect(GraphStoreError.onNetworkDrive(directory).description
            == texts["target-on-network-drive"])
        for (synced, code) in [(false, "protected-folder"), (true, "protected-folder-in-icloud")] {
            #expect(GraphPlaces.warning(for: directory, maySyncWithICloud: synced) == texts[code])
        }
    }

    @Test func refusesICloudDriveByAnyName() throws {
        let places = GraphPlaces(home: home)
        let drive = "Library/Mobile Documents/com~apple~CloudDocs"
        // There is no iCloud Drive yet.
        try places.check(home.appending(path: "\(drive)/g"))
        try make("\(drive)/empty")
        try make("Graphs")
        try link("drive", to: drive)
        try link("empty", to: "\(drive)/empty")
        for path in [drive, "\(drive)/g", "drive/g", "drive/missing/g", "empty", "Graphs/../drive/g"] {
            let directory = home.appending(path: path)
            #expect(throws: GraphStoreError.inICloudDrive(directory), "\(path)") {
                try places.check(directory)
            }
        }
        for path in ["Graphs/g", "missing/g", "Library/g", "Library/Mobile Documents 2/g"] {
            try places.check(home.appending(path: path))
        }
    }

    @Test func refusesNetworkDrivesByAnyName() throws {
        let share = realPath(home.path) + "/share"
        let places = GraphPlaces(home: home) { path in
            FileID(path) == nil ? nil : !(path + "/").hasPrefix(share + "/")
        }
        try make("share/folder")
        try make("Graphs")
        try link("link", to: "share/folder")
        for path in ["share", "share/g", "share/missing/g", "link/g", "Graphs/../share/g"] {
            let directory = home.appending(path: path)
            #expect(throws: GraphStoreError.onNetworkDrive(directory), "\(path)") {
                try places.check(directory)
            }
        }
        for path in ["Graphs/g", "missing/g", "share 2/g"] {
            try places.check(home.appending(path: path))
        }
    }

    /// macOS mounts its automounter there, which has no local disk, as a network drive has none.
    @Test func knowsLocalDisks() throws {
        let mount = "/System/Volumes/Data/home"
        #expect(GraphPlaces.onLocalDisk(mount) == false)
        #expect(throws: GraphStoreError.onNetworkDrive(URL(filePath: "\(mount)/g"))) {
            try GraphPlaces().check(URL(filePath: "\(mount)/g"))
        }
        try make("Graphs")
        #expect(GraphPlaces.onLocalDisk(home.path) == true)
        #expect(GraphPlaces.onLocalDisk(home.path + "/missing") == nil)
    }

    @Test func warnsOfProtectedFolders() throws {
        let places = GraphPlaces(home: home)
        for name in ["Documents", "Desktop", "Downloads", "Graphs"] { try make(name) }
        try link("link", to: "Documents")
        for path in ["Documents/g", "Desktop/a/g", "Downloads/g", "link/g"] {
            let warning = places.warning(for: home.appending(path: path))
            #expect(warning?.contains("(protected-folder)") == true, "\(path)")
            #expect(warning?.contains("iCloud") == (path != "Downloads/g"), "\(path)")
        }
        #expect(places.warning(for: home.appending(path: "Graphs/g")) == nil)
        #expect(places.warning(for: home.appending(path: "Documents 2/g")) == nil)
    }
}
