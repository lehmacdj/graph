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
            var version = first
            version.content = best(of: versions.filter { $0.content.hash == first.content.hash })!
            return version
        }
    }

    /// The content to use of versions with the same one, nil if there are none. Only one of them may
    /// carry the bytes, and those of one may be damaged and those of another intact. Damaged ones
    /// come before a file, which may be missing: a rebuild brings back the bytes, unless a version
    /// without them replaced theirs.
    static func best(of versions: [DataVersion]) -> DataContent? {
        let contents = versions.map(\.content)
        guard contents.count > 1 else { return contents.first }
        let carriers = contents.compactMap { content in
            if case .content(let hash, _, let inline?) = content { (content, hash, inline) } else { nil }
        }
        return carriers.first { (try? $0.1.checked($0.2)) != nil }?.0 ?? carriers.first?.0
            ?? contents.first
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
        if Set(versions.map(\.content.hash)).count > 1 {
            self = .conflict(versions)
        } else if case .content(let hash, let size, let inline)? =
            DataVersion.best(of: versions)
        {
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
