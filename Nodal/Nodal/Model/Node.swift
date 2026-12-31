//
//  NodeValue.swift
//  Nodal
//
//  Created by Devin Lehmacher on 11/4/24.
//

import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// An edge label (a transition). In a graph whose labels are texts it is its text, compared exactly:
/// as a sequence of Unicode code points. Swift's `String` `==` and hashing apply canonical
/// equivalence, which would make `café` written with a combining accent and `café` written
/// precomposed one label, so that one of the two edges could not be shown or deleted.
///
/// In a graph whose labels are nodes, `identity` says which label it is, and `text` is only what it
/// is shown by.
struct EdgeLabel: Hashable, Comparable, Sendable, ExpressibleByStringLiteral, CustomStringConvertible {
    /// The id of the label's node if its text isn't known.
    let text: String
    let isTextKnown: Bool
    /// The text's file, if the text isn't known because that isn't on this device.
    let missingText: ContentHash?
    let identity: GraphLabel.Identity?
    /// Whether the data that gives the label its name is in conflict.
    let isInConflict: Bool

    init(_ text: String) {
        self.text = text
        isTextKnown = true
        missingText = nil
        identity = nil
        isInConflict = false
    }

    init(stringLiteral text: String) {
        self.init(text)
    }

    init(_ label: GraphLabel) {
        text = label.shownText ?? label.id.text
        isTextKnown = label.shownText != nil
        missingText = label.missingText
        identity = label.identity
        isInConflict = label.isNameInConflict
    }

    /// Whether an edge with this label out of a tag node or a list node says that its sink is in it.
    /// Where labels are texts, every label does.
    var isMembership: Bool { identity?.isMembership ?? true }

    /// Whether an edge with this label says nothing besides its membership: the label is the member
    /// label, or `""` where labels are texts.
    var isMemberLabel: Bool {
        identity == nil ? text.isEmpty : identity == .node(GraphLogStore.SystemNodes.member)
    }

    static func == (lhs: EdgeLabel, rhs: EdgeLabel) -> Bool {
        lhs.identity == rhs.identity && lhs.isInConflict == rhs.isInConflict
            && lhs.text.utf8.elementsEqual(rhs.text.utf8)
    }

    func hash(into hasher: inout Hasher) {
        hasher.combine(identity)
        hasher.combine(text.utf8.count)
        for byte in text.utf8 {
            hasher.combine(byte)
        }
    }

    /// Code point order (UTF-8 byte order is code point order), with labels whose text isn't known
    /// last. Different labels with one text are ordered by their nodes.
    static func < (lhs: EdgeLabel, rhs: EdgeLabel) -> Bool {
        if lhs.isTextKnown != rhs.isTextKnown { return lhs.isTextKnown }
        if !lhs.text.utf8.elementsEqual(rhs.text.utf8) {
            return lhs.text.utf8.lexicographicallyPrecedes(rhs.text.utf8)
        }
        return lhs.tieBreaker < rhs.tieBreaker
    }

    /// Plain labels with one text are one label, so at most one of the labels with a text has none.
    private var tieBreaker: String {
        if case .node(let node)? = identity { node.text } else { "" }
    }

    var description: String { text }
}

/// The contents that a node's data is in conflict between, as they were when it was read
/// (docs/storage-sync-next/data-conflicts-in-use.md).
struct DataConflict: Equatable, Sendable {
    struct Version: Hashable, Sendable, Identifiable {
        let content: DataContent
        /// What the user calls the device that wrote it.
        let device: String
        let written: Date

        var id: ContentHash? { content.hash }
        var isDeletion: Bool { content.hash == nil }
    }

    /// The node whose data it is.
    let node: NID
    /// The earliest first.
    let versions: [Version]
    /// The writes that they come from. A choice between the versions replaces only these.
    let seen: SeenVersions
    /// Whether each version that isn't a deletion can get a node of its own.
    let canKeepAll: Bool
}

/// What a graph whose labels are nodes says of a node besides its edges.
struct NodeFacts: Equatable, Sendable {
    /// When the nodes that it has edges with were last changed, if that is known.
    let neighborsModified: [NID: Date]
    /// Nil if its data isn't in conflict.
    let conflict: DataConflict?
    /// The conflicts in the data of the nodes that name it, if it is a label.
    let nameConflicts: [DataConflict]
    /// Whether it was merged into another node, and something new was added to it since.
    let isReappearedStub: Bool
    /// Whether another device or program, or the user, deleted it.
    let isDeleted: Bool
}

/// What a link shows of the node that it leads to, besides that node's data.
struct LinkedNode: Equatable, Sendable {
    let tags: Set<EdgeLabel>
    /// Whether its data is in conflict.
    let isInConflict: Bool
    /// See ``NodeFacts/isReappearedStub``.
    let isReappearedStub: Bool
}

@dynamicMemberLookup
struct Node<Augmentation: Sendable>: Identifiable, Sendable {
    let id: NID
    let outgoing: [EdgeLabel: Set<NID>]
    let incoming: [EdgeLabel: Set<NID>]
    /// Nil in a graph whose labels are texts.
    let facts: NodeFacts?

    /// Generally prefer using fields of the augmentation direction. They are exposed via @dynamicMemberLookup
    let augmentation: Augmentation

    subscript<T>(dynamicMember member: KeyPath<Augmentation, T>) -> T {
        augmentation[keyPath: member]
    }
}

extension Node: Equatable where Augmentation: Equatable {}

extension Node {
    func withAugmentation<NewAugmentation>(_ newAugmentation: NewAugmentation) -> Node<NewAugmentation> {
        Node<NewAugmentation>(
            id: id,
            outgoing: outgoing,
            incoming: incoming,
            facts: facts,
            augmentation: newAugmentation
        )
    }

    func withoutAugmentation() -> Node<NoAugmentation> {
        self.withAugmentation(NoAugmentation())
    }
    
    var outgoingTransitions: [NodeTransition] {
        outgoing.flatMap { (transition, destinations) in
            destinations.map { NodeTransition(transition: transition, nid: $0) }
        }
    }

    var incomingTransitions: [NodeTransition] {
        incoming.flatMap { (transition, sources) in
            sources.map { NodeTransition(transition: transition, nid: $0) }
        }
    }
}
