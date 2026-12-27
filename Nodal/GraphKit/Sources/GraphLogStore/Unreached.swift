import Foundation
import GraphLog

/// Garbage collection, asked about one node
/// (docs/storage-sync-next/data-conflicts-in-use.md, Garbage collection).
extension LabelReader {
    /// Whether `gc` in `ge` lists the node: no path from the origin or from `tags` leads to it, and it
    /// isn't left out as a label, say, or as a part of the trees of tags and types.
    func isUnreached(_ node: NodeID) throws -> Bool {
        try !SystemNodes.fixedIDs.contains(node) && !isLedTo(node) && !isPartOfLabel(node)
            && !isPartOfTree(node) && !isPlainStub(node)
    }

    /// Follows the edges back, so it reads only what leads to the node.
    private func isLedTo(_ node: NodeID) throws -> Bool {
        try tables.db.row(
            """
            WITH RECURSIVE above(n) AS (
              VALUES (?1) UNION SELECT e.s FROM above CROSS JOIN edge e ON e.o = above.n)
            SELECT 1 FROM above WHERE n IN (?2, ?3) LIMIT 1
            """, [node, NodeID.origin, SystemNodes.tags]) != nil
    }

    private func isLabel(_ node: NodeID) throws -> Bool {
        try tables.db.row(
            """
            SELECT 1 FROM edge WHERE l = ?1
            UNION ALL SELECT 1 FROM edge WHERE o = ?1 AND s IN (?2, ?3) LIMIT 1
            """, [node, SystemNodes.labels, SystemNodes.plainLabels]) != nil
    }

    /// Whether the node is a label, or a name or description of one.
    private func isPartOfLabel(_ node: NodeID) throws -> Bool {
        try isLabel(node) || tables.edges(.sink, node).contains {
            try [SystemNodes.name, SystemNodes.descriptionLabel].contains($0.label) && isLabel($0.source)
        }
    }

    /// Whether the node is a tag, a type, an extension or the domain of an import URL, or groups types.
    private func isPartOfTree(_ node: NodeID) throws -> Bool {
        let trees = [SystemNodes.tags, SystemNodes.mimeTypes, SystemNodes.fileExtensions, SystemNodes.https]
        func parents(_ node: NodeID) throws -> [NodeID] {
            try tables.edges(.sink, node).filter { $0.label != SystemNodes.member }.map(\.source)
        }
        return try parents(node).contains {
            try trees.contains($0) || parents($0).contains(SystemNodes.mimeTypes)
        }
    }

    private func isPlainStub(_ node: NodeID) throws -> Bool {
        try !redirects(from: node).isEmpty && !isReappearedStub(node)
    }
}
