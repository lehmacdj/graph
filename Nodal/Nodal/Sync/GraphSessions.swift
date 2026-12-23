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
final class GraphSessions {
    static let shared = GraphSessions()

    private var repositories: [URL: Task<LogGraphRepository, any Error>] = [:]

    /// The repository of the graph in `directory`, opening it the first time.
    func repository(for directory: URL) async throws -> LogGraphRepository {
        let key = directory.standardizedFileURL
        if let opening = repositories[key] {
            return try await opening.value
        }
        let opening = Task {
            try await LogGraphRepository.open(
                key, options: LogStore.Options(onNotice: WriteNotices.shared.receive))
        }
        repositories[key] = opening
        do {
            return try await opening.value
        } catch {
            repositories[key] = nil
            throw error
        }
    }
}

/// A readable description of an error that keeps its domain and code.
func describe(_ error: any Error) -> String {
    if let described = error as? any LocalizedError & CustomStringConvertible {
        return described.description
    }
    let nsError = error as NSError
    return "\(nsError.localizedDescription) (\(nsError.domain) \(nsError.code))"
}
