//
//  AppGraphs.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/21/26.
//

import Foundation
import GraphLogStore

/// Where a graph that the app opens lives.
enum GraphLocation: Hashable {
    /// A folder the user picked (security-scoped): node files, or on a Mac a SQLite graph.
    case folder(URL)
    /// A SQLite graph in the app's own Application Support (iOS).
    case appGraph(URL)

    var url: URL {
        switch self {
        case .folder(let url), .appGraph(let url): url
        }
    }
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
            .filter { LogStore.isGraph($0) }
            .sorted { $0.lastPathComponent.localizedStandardCompare($1.lastPathComponent) == .orderedAscending }
    }

    struct InvalidName: LocalizedError, CustomStringConvertible {
        let name: String
        var description: String { "\"\(name)\" can't be the name of a graph: use a non-empty name without \"/\"" }
        var errorDescription: String? { description }
    }

    private static func validated(_ name: String, in directory: URL = directory) throws -> URL {
        let trimmed = name.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !trimmed.isEmpty, !trimmed.contains("/"), !trimmed.hasPrefix(".") else {
            throw InvalidName(name: name)
        }
        return url(named: trimmed, in: directory)
    }

    /// Creates a new local graph.
    static func create(named name: String) async throws -> URL {
        let url = try validated(name)
        _ = try await LogGraphRepository.createGraph(at: url, options: .app)
        return url
    }
}
