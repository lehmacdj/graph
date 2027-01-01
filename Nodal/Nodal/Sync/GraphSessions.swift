//
//  GraphSessions.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/21/26.
//

import Foundation
import GraphLogStore
import GraphStore
import GraphSync

/// The open SQLite graphs, shared by every window.
@MainActor
@Observable
final class GraphSessions {
    static let shared = GraphSessions()

    @ObservationIgnored private var repositories: [URL: Task<LogGraphRepository, any Error>] = [:]
    /// How often the graph in a directory has become another one.
    private var openings: [URL: Int] = [:]

    /// The repository of the graph in `directory`, opening it the first time.
    func repository(for directory: URL) async throws -> LogGraphRepository {
        let key = directory.standardizedFileURL
        if let opening = repositories[key] {
            return try await opening.value
        }
        let opening = Task {
            try await LogGraphRepository.open(key, options: .app)
        }
        repositories[key] = opening
        do {
            return try await opening.value
        } catch {
            repositories[key] = nil
            throw error
        }
    }

    /// Has every window open the graph in `directory` again, since it has become another one, as after
    /// a merge.
    func reopen(_ directory: URL) {
        let key = directory.standardizedFileURL
        repositories[key] = nil
        openings[key, default: 0] += 1
    }

    /// What the user is to know of the last graph that was removed from this device.
    struct Removal: Equatable {
        let directory: URL
        let text: String
    }
    private(set) var removal: Removal?
    /// What the user is to know of the removals that the app's last end interrupted.
    var removalProblems: [String] = []

    /// Has every window close the graph that was in `directory`. A new one can take its name.
    func remove(_ directory: URL, saying text: String) {
        reopen(directory)
        removal = Removal(directory: directory.standardizedFileURL, text: text)
    }

    func forgetRemoval() { removal = nil }

    /// Changes when the graph in `directory` has to be opened again.
    func opening(of directory: URL) -> Int { openings[directory.standardizedFileURL, default: 0] }
}

extension LogStore.Options {
    /// Those of every graph that the app opens or creates.
    @MainActor static let app = LogStore.Options(
        program: Bundle.main.program(named: "nodal"), onNotice: WriteNotices.shared.receive)
}

/// A readable description of an error that keeps its domain and code.
func describe(_ error: any Error) -> String { SyncAdvice.app.adapted(GraphStore.describe(error)) }
