//
//  GraphSessions.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/21/26.
//

import Foundation
import GraphLogStore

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

    /// Changes when the graph in `directory` has to be opened again.
    func opening(of directory: URL) -> Int { openings[directory.standardizedFileURL, default: 0] }
}

extension LogStore.Options {
    /// Those of every graph that the app opens or creates.
    @MainActor static let app = LogStore.Options(
        program: Bundle.main.program(named: "nodal"), onNotice: WriteNotices.shared.receive)
}

/// A readable description of an error that keeps its domain and code.
func describe(_ error: any Error) -> String {
    if let described = error as? any LocalizedError & CustomStringConvertible {
        return described.description
    }
    let nsError = error as NSError
    return "\(nsError.localizedDescription) (\(nsError.domain) \(nsError.code))"
}
