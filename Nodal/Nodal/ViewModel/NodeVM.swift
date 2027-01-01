//
//  NodeVM.swift
//  Nodal
//
//  Created by Devin Lehmacher on 3/27/23.
//

import Foundation
import GraphLogStore
import Observation

struct NodeState {
    let data: NeededData
    let favoriteLinks: [AnyTransitionVM]?
    let links: [AnyTransitionVM]
    let worseLinks: [AnyTransitionVM]?
    let backlinks: [AnyTransitionVM]
    /// The links from the tag nodes that the node is in. `backlinks` leaves out those whose label says
    /// nothing else.
    let tags: [AnyTransitionVM]
    /// Nil if the data isn't in conflict.
    var conflict: DataConflict?
    /// Of the nodes that name this one, if it is a label.
    var nameConflicts: [DataConflict] = []
    /// See ``NodeFacts/isReappearedStub``.
    var isReappearedStub = false
    /// See ``NodeFacts/isDeleted``.
    var isDeleted = false

    /// Of the list of rows.
    struct ListSection: Identifiable {
        let title: String?
        let rows: [AnyTransitionVM]
        var isShownEmpty = false
        var id: String? { title }
    }

    /// From top to bottom, both on the screen and for the places of the rows.
    var sections: [ListSection] {
        [
            ListSection(title: "Favorites", rows: favoriteLinks ?? []),
            ListSection(title: nil, rows: links, isShownEmpty: true),
            ListSection(title: "Tags", rows: tags),
            ListSection(title: "Backlinks", rows: backlinks, isShownEmpty: true),
            ListSection(title: "Worse", rows: worseLinks ?? []),
        ].filter { !$0.rows.isEmpty || $0.isShownEmpty }
    }

    var rows: [AnyTransitionVM] { sections.flatMap(\.rows) }
}

enum NodeSection: Equatable {
    case favorites
    case worse
    case other
    case backlink
    /// A link from a tag node with these names.
    case tag(names: [EdgeLabel])

    var direction: Direction {
        switch self {
        case .favorites, .worse, .other: .forward
        case .backlink, .tag: .backward
        }
    }

    var tagNames: [EdgeLabel] {
        if case .tag(let names) = self { names } else { [] }
    }
}

enum NodeSortOrder: CaseIterable {
    static let allCases: [NodeSortOrder] = [
        .transitionThenTimestamp(timestampOrder: .newerFirst),
        .transitionThenTimestamp(timestampOrder: .olderFirst),
        .timestampThenTransition(timestampOrder: .newerFirst),
        .timestampThenTransition(timestampOrder: .olderFirst),
    ]

    enum TimestampOrder {
        case newerFirst
        case olderFirst
    }
    case transitionThenTimestamp(timestampOrder: TimestampOrder)
    case timestampThenTransition(timestampOrder: TimestampOrder)

    var name: String {
        switch self {
        case .transitionThenTimestamp(.newerFirst):
            "Transition, then timestamp, newer first"
        case .timestampThenTransition(.newerFirst):
            "Timestamp, newer first"
        case .timestampThenTransition(.olderFirst):
            "Timestamp, older first"
        case .transitionThenTimestamp(.olderFirst):
            "Transition, then timestamp, older first"
        }
    }

    /// we just cycle between the things that have the same timestamp order; switching timestamp order in this cycle is confusing
    /// switching between newer/older first must be accomplished by the context menu
    var next: Self {
        switch self {
        case .transitionThenTimestamp(.newerFirst):
            .timestampThenTransition(timestampOrder: .newerFirst)
        case .timestampThenTransition(.newerFirst):
            .transitionThenTimestamp(timestampOrder: .newerFirst)
        case .timestampThenTransition(.olderFirst):
            .transitionThenTimestamp(timestampOrder: .olderFirst)
        case .transitionThenTimestamp(.olderFirst):
            .timestampThenTransition(timestampOrder: .olderFirst)
        }
    }
}

@MainActor
protocol NodeVM: Observable {
    var nid: NID { get }

    var state: Loading<NodeState> { get }

    func subscribe() async

    func reload() async

    var sortOrder: NodeSortOrder { get set }

    /// Tags the node, as the CLI's `tag #tag node` does. Throws if the graph refused it or it failed.
    func addTag(_ tag: String) async throws

    /// See ``GraphRepository/tagUpdates(where:)``.
    func tagUpdates(
        where isWanted: @escaping @Sendable (EdgeLabel) -> Bool
    ) async -> any AsyncSequence<FoundTags, Error>

    /// Asks for the node's data that is offered, or again after it was unavailable
    /// (``GraphRepository/retryData(of:at:)``).
    func retryData(at url: URL) async

    /// See ``GraphRepository/isEditable``.
    var isEditable: Bool { get }

    /// A file with the node's data for other programs (``GraphRepository/dataFile(of:)``).
    func dataFile() async throws -> URL

    /// Nil if the node has no data, or data in conflict, or if the graph says nothing of it.
    func dataDescription() async -> DataDescription?

    /// Keeps one version of data in conflict.
    func keep(_ version: DataConflict.Version, in conflict: DataConflict) async throws

    /// Gives each version of data in conflict a node of its own.
    func keepAll(in conflict: DataConflict) async throws

    /// See ``GraphRepository/dataUpdates(of:downloading:)``.
    func dataUpdates(of version: DataConflict.Version, downloading: Bool) async -> AsyncStream<Loading<LocalData>>

    /// See ``GraphRepository/edgesDeleted(with:)``.
    func edgesDeleted() async throws -> DeletedEdges

    /// Throws if the graph refused the deletion or it failed.
    func forceRemove() async throws
}

/// Hacky struct for adopting NavigationStack
struct NavToNode {
    let nid: NID
    let vm: AnyNodeVM
}

extension NavToNode: CustomStringConvertible {
    var description: String {
        "NavToNode:\(nid)"
    }
}

extension NavToNode: Equatable {
    static func == (lhs: NavToNode, rhs: NavToNode) -> Bool {
        lhs.nid == rhs.nid
    }
}

extension NavToNode: Hashable {
    func hash(into hasher: inout Hasher) {
        nid.hash(into: &hasher)
    }
}

extension NodeVM {
    var nav: NavToNode {
        NavToNode(nid: nid, vm: eraseToAnyNodeVM())
    }
}
