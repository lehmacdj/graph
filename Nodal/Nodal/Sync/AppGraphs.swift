//
//  AppGraphs.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/21/26.
//

import Foundation
import GraphStore
import SyncService

/// Where a graph that the app opens lives.
enum GraphLocation: Hashable {
    /// A folder the user picked (security-scoped): node files, or on a Mac a SQLite graph that
    /// `graph-syncd` syncs.
    case folder(URL)
    /// A SQLite graph in the app's own Application Support (iOS), which the app syncs itself.
    case appGraph(URL)
}

/// The SQLite graphs in the app's Application Support. On iOS a graph's database must be on the
/// device (never in iCloud Drive), and only this app opens it.
enum AppGraphs {
    static var directory: URL {
        URL.applicationSupportDirectory.appending(path: "Graphs", directoryHint: .isDirectory)
    }

    static func url(named name: String, in directory: URL = directory) -> URL {
        directory.appending(path: name, directoryHint: .isDirectory)
    }

    /// The graphs' directories, by name.
    static func list() -> [URL] {
        let contents = (try? FileManager.default.contentsOfDirectory(
            at: directory,
            includingPropertiesForKeys: nil,
            options: [.skipsHiddenFiles]
        )) ?? []
        return contents
            .filter { GraphStore.isGraph($0) }
            .sorted { $0.lastPathComponent.localizedStandardCompare($1.lastPathComponent) == .orderedAscending }
    }

    struct InvalidName: Error, CustomStringConvertible {
        let name: String
        var description: String { "\"\(name)\" can't be the name of a graph: use a non-empty name without \"/\"" }
    }

    private static func validated(_ name: String, in directory: URL = directory) throws -> URL {
        let trimmed = name.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !trimmed.isEmpty, !trimmed.contains("/"), !trimmed.hasPrefix(".") else {
            throw InvalidName(name: name)
        }
        return url(named: trimmed, in: directory)
    }

    /// Creates a new local graph (sync can be enabled later in its settings).
    static func create(named name: String) async throws -> URL {
        let url = try validated(name)
        _ = try await SQLiteGraphRepository.createGraph(at: url)
        return url
    }

    struct InvalidGraphID: Error, CustomStringConvertible {
        let text: String
        var description: String { "\"\(text)\" isn't a graph id: it has 32 hexadecimal digits" }
    }

    /// Creates the graph as a new device of an existing synced graph: an empty synced store with that
    /// graph id, which the engine fills by downloading everything. The settings, and the credentials
    /// if both fields are entered, are saved only once the graph is created, so a join that fails
    /// (under the name of an existing graph, say) changes no settings or credentials. If saving the
    /// credentials fails, the graph exists and the error is thrown: they can be entered in its sync
    /// settings.
    static func join(
        named name: String,
        graphID text: String,
        settings: SyncSettings,
        accessKeyID: String = "",
        secretAccessKey: String = "",
        in directory: URL = directory,
        defaults: UserDefaults = .standard,
        credentials: any CredentialStore = KeychainCredentialStore.shared
    ) async throws -> URL {
        let url = try validated(name, in: directory)
        let trimmed = text.trimmingCharacters(in: .whitespacesAndNewlines).lowercased()
        guard let graphID = GraphID(hex: trimmed) else { throw InvalidGraphID(text: text) }
        _ = try await GraphStore.create(at: url, mode: .synced, graphID: graphID)
        try settings.save(forGraph: url, defaults: defaults)
        try credentials.saveIfEntered(accessKeyID: accessKeyID, secretAccessKey: secretAccessKey)
        return url
    }
}
