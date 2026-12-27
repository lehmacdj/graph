import Foundation
import GraphLog

/// A node with a fixed id that programs know
/// (docs/storage-sync-next/labels-and-system-nodes.md, System nodes).
public struct SystemNode: Sendable {
    public let id: NodeID
    public let name: String
    let parent: String?
    /// Whether it is a label that programs write.
    public let isLabel: Bool
    let isIndexed: Bool
    let description: (id: NodeID, text: String)?
}

/// The table of system nodes, from `shared/system-nodes.json`.
public enum SystemNodes {
    private struct File: Decodable {
        struct Text: Decodable {
            let id, text: String
        }
        struct Node: Decodable {
            let id, name: String
            let parent: String?
            let systemLabel, indexed, nodeFilesOnly: Bool?
            let description: Text?
        }
        let nodes: [Node]
        let plainLabels: [Text]
    }

    // The file is part of the program, so it is what the tests found it to be.
    private static let file = try! JSONDecoder().decode(
        File.self, from: Data(PackageResources.system_nodes_json))

    /// Those of a graph whose labels are nodes.
    public static let all: [SystemNode] = file.nodes.filter { $0.nodeFilesOnly != true }.map {
        SystemNode(
            id: NodeID($0.id)!, name: $0.name, parent: $0.parent,
            isLabel: $0.systemLabel == true, isIndexed: $0.indexed == true,
            description: $0.description.map { (NodeID($0.id)!, $0.text) })
    }

    /// The plain labels with fixed ids, which spell the names of the hierarchy.
    static let hierarchyLabels = Dictionary(
        uniqueKeysWithValues: file.plainLabels.map { ($0.text, NodeID($0.id)!) })

    /// Every node that has a fixed id.
    public static let fixedIDs = Set(
        all.map(\.id) + all.compactMap(\.description?.id) + hierarchyLabels.values)

    /// Those whose data can't be changed: all but the plain labels of the
    /// hierarchy, whose texts only decide what the user types and sees.
    static let idsWithFixedData = fixedIDs.subtracting(hierarchyLabels.values)

    static let labelNames = Dictionary(
        uniqueKeysWithValues: all.filter(\.isLabel).map { ($0.id, $0.name) })

    private static func named(_ name: String) -> NodeID { all.first { $0.name == name }!.id }

    public static let tags = named("tags")
    /// The label index.
    static let labels = named("labels")
    /// The node with the membership edges of the plain labels.
    static let plainLabels = named("plain-labels")
    /// The label that says that a node is in something.
    public static let member = named(".")
    static let name = named("name")
    static let descriptionLabel = named("description")
    public static let mimeTypes = named("mime-types")
    public static let favorites = named("favorites")
    public static let worse = named("worse")
    static let mergedInto = named("merged-into")
    /// The label of the edge from a type to a more general one.
    static let kindOf = named("kind-of")
    static let fileExtensions = named("file-extensions")
    /// The node of the import URLs.
    static let https = named("https")

    /// The hierarchy, the index entries of the system labels, and their
    /// descriptions.
    static let edges: [LogEdge] = all.flatMap { node -> [LogEdge] in
        var edges: [LogEdge] = []
        if let parent = node.parent {
            edges.append(LogEdge(
                source: named(parent), label: hierarchyLabels[node.name]!, sink: node.id))
        }
        if node.isIndexed {
            edges.append(LogEdge(
                source: labels, label: hierarchyLabels[node.name]!, sink: node.id))
        }
        if let description = node.description {
            edges.append(LogEdge(
                source: node.id, label: descriptionLabel, sink: description.id))
        }
        return edges
    }
}
