import Foundation
import GraphStore

/// A place in object storage that a graph syncs with, as the configuration
/// names it. `sync_state.remote` holds it as JSON.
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

/// A graph and where it syncs (docs/storage-sync-next/rebuilding-and-recovery.md, The place of a
/// graph). Two are the same only if all parts are, byte by byte.
public struct GraphPlace: Sendable, Equatable, CustomStringConvertible {
    public var graph: GraphID
    /// Nil if a database records none, as that of a local graph.
    public var remote: SyncRemote?

    public init(_ graph: GraphID, _ remote: SyncRemote?) {
        self.graph = graph
        self.remote = remote
    }

    public var description: String {
        "graph \(graph.hex)" + (remote.map { " with \($0)" } ?? ", which no bucket holds")
    }
}

extension RemoteOptions {
    /// What tells this place from others. The region doesn't.
    public var remote: SyncRemote { SyncRemote(endpoint: endpoint, bucket: bucket, prefix: prefix) }
}

extension LogTables {
    func remote(_ key: String) throws -> SyncRemote? { try json(key) }

    func setRemote(_ key: String, _ remote: SyncRemote) throws { try setJSON(key, remote) }
}

/// A command for a user who may have to add a region, which no database records.
/// - Parameter arguments: as a shell takes them.
package func shellCommand(_ program: String, _ arguments: String..., at remote: SyncRemote?) -> String {
    let words = arguments.joined(separator: " ")
    guard let remote else { return shellCommand(program, words) }
    return shellCommand(
        program, words, "--endpoint", shellQuoted(remote.endpoint), "--bucket",
        shellQuoted(remote.bucket), "--prefix", shellQuoted(remote.prefix))
        + " (and --region if the bucket needs another one than auto)"
}
