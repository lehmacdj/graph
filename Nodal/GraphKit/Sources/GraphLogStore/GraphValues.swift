import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// The place of a node in an edge.
public enum EdgePlace: String, Sendable, CaseIterable {
    case source = "s"
    case label = "l"
    case sink = "o"
}

/// When a node was created and last changed, as far as the changes say.
public struct NodeTimes: Hashable, Sendable {
    public var created: HLC?
    public var modified: HLC?
}

/// Names what one action created, in this database: the number of the action's
/// change, and its index in there. It never comes to mean anything else.
public struct LocalTag: Hashable, Sendable {
    /// `change.n`
    public var change: Int64
    public var index: UInt64

    public init(change: Int64, index: UInt64) {
        self.change = change
        self.index = index
    }
}

/// A current version of a node's data: one set-data that nothing replaced.
public struct DataVersion: Hashable, Sendable {
    public var tag: LocalTag
    public var content: DataContent
    public var timestamp: HLC
    /// Who wrote it.
    public var device: DeviceID

    /// The first version with each of the different contents. `versions` are in
    /// the order of `LogTables.dataVersions`, the earliest first.
    static func contents(of versions: [DataVersion]) -> [DataVersion] {
        var seen: Set<ContentHash?> = []
        return versions.filter { seen.insert($0.content.hash).inserted }.map { first in
            // Only one of two versions with the same content may carry it.
            let carrier = versions.first {
                guard case .content(let hash, _, .some) = $0.content else { return false }
                return hash == first.content.hash
            }
            var version = first
            version.content = (carrier ?? first).content
            return version
        }
    }
}

/// Versions of a node's data that a user saw, for a later change to replace.
public struct SeenVersions: Hashable, Sendable {
    public var tags: [LocalTag]

    public init(tags: [LocalTag]) { self.tags = tags }
}

/// What the current versions of a node's data amount to
/// (docs/storage-sync-next/merge-semantics.md, Node data).
public enum NodeData: Hashable, Sendable {
    case none
    /// Every current version has this content.
    case content(hash: ContentHash, size: UInt64, inline: Data?)
    /// The versions have different contents, and the user has to choose.
    case conflict([DataVersion])

    init(_ versions: [DataVersion]) {
        // Only one of two versions with the same content may carry it.
        let first = versions.first {
            if case .content(_, _, .some) = $0.content { true } else { false }
        } ?? versions.first
        if Set(versions.map(\.content.hash)).count > 1 {
            self = .conflict(versions)
        } else if case .content(let hash, let size, let inline)? = first?.content {
            self = .content(hash: hash, size: size, inline: inline)
        } else {
            self = .none
        }
    }
}

extension ContentHash {
    /// The bytes that the database has for data with this hash, which are never used without this
    /// check: damaged ones could be taken for the data, and be saved as a new version of it.
    public func checked(_ inline: Data) throws -> Data {
        guard ContentHash(of: inline) == self else { throw LogStoreError.inlineDataDamaged(self) }
        return inline
    }
}

extension DataContent {
    /// Nil for a deletion.
    public var hash: ContentHash? {
        if case .content(let hash, _, _) = self { hash } else { nil }
    }
}
