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

/// A current version of a node's data: one set-data that nothing replaced.
public struct DataVersion: Hashable, Sendable {
    public var tag: ActionTag
    public var content: DataContent
    public var timestamp: HLC

    /// The first version with each of the different contents, the earliest
    /// first.
    static func contents(of versions: [DataVersion]) -> [DataVersion] {
        let versions = versions.sorted { ($0.timestamp, $0.tag) < ($1.timestamp, $1.tag) }
        var seen: Set<ContentHash?> = []
        return versions.filter { seen.insert($0.content.hash).inserted }.map { first in
            // Only one of two versions with the same content may carry it.
            let carrier = versions.first {
                guard case .content(let hash, _, .some) = $0.content else { return false }
                return hash == first.content.hash
            }
            return DataVersion(
                tag: first.tag, content: (carrier ?? first).content, timestamp: first.timestamp)
        }
    }
}

/// Versions of a node's data that a user saw, for a later change to replace.
public struct SeenVersions: Hashable, Sendable {
    public var tags: [ActionTag]
    /// `meta.tag_generation` when they were read. Once that has risen, a tag
    /// may name another write, and the change is refused.
    public var generation: UInt64

    public init(tags: [ActionTag], generation: UInt64) {
        self.tags = tags
        self.generation = generation
    }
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

extension DataContent {
    /// Nil for a deletion.
    public var hash: ContentHash? {
        if case .content(let hash, _, _) = self { hash } else { nil }
    }
}
