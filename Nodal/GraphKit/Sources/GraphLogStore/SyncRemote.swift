import Foundation
import GraphStore

/// A place in object storage that a graph syncs with, as the configuration
/// names it. `sync_state.remote` and `repair_remote` hold it as JSON.
public struct SyncRemote: Codable, Sendable, Equatable, CustomStringConvertible {
    public var endpoint: String
    public var bucket: String
    /// Without a leading or trailing slash; may be empty.
    public var prefix: String

    public init(endpoint: String, bucket: String, prefix: String) {
        self.endpoint = endpoint
        self.bucket = bucket
        self.prefix = prefix
    }

    /// By the bytes, as object storage compares names. Strings are also equal if
    /// they only look the same.
    public static func == (one: SyncRemote, other: SyncRemote) -> Bool {
        one.parts.map { Array($0.utf8) } == other.parts.map { Array($0.utf8) }
    }

    private var parts: [String] { [endpoint, bucket, prefix] }

    public var description: String {
        "\(endpoint) bucket \(bucket)" + (prefix.isEmpty ? "" : " prefix \(prefix)")
    }
}

extension LogTables {
    func remote(_ key: String) throws -> SyncRemote? {
        try syncState(key)?.text.flatMap {
            try? JSONDecoder().decode(SyncRemote.self, from: Data($0.utf8))
        }
    }

    func setRemote(_ key: String, _ remote: SyncRemote) throws {
        let encoder = JSONEncoder()
        encoder.outputFormatting = [.sortedKeys, .withoutEscapingSlashes]
        try setSyncState(key, String(decoding: try encoder.encode(remote), as: UTF8.self))
    }
}
