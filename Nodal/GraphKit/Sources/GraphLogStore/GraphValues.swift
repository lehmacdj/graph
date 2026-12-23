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
