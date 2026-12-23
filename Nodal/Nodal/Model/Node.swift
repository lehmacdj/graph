//
//  NodeValue.swift
//  Nodal
//
//  Created by Devin Lehmacher on 11/4/24.
//

/// An edge label (a transition), compared exactly: as a sequence of Unicode code points
/// (docs/storage-sync.md at 809106c0, Text is compared exactly). Swift's `String` `==` and hashing apply
/// canonical equivalence, which would make `café` written with a combining accent and `café`
/// written precomposed one label, so that one of the two edges could not be shown or deleted.
struct EdgeLabel: Hashable, Comparable, Sendable, ExpressibleByStringLiteral, CustomStringConvertible {
    let text: String

    init(_ text: String) {
        self.text = text
    }

    init(stringLiteral text: String) {
        self.text = text
    }

    static func == (lhs: EdgeLabel, rhs: EdgeLabel) -> Bool {
        lhs.text.utf8.elementsEqual(rhs.text.utf8)
    }

    func hash(into hasher: inout Hasher) {
        hasher.combine(text.utf8.count)
        for byte in text.utf8 {
            hasher.combine(byte)
        }
    }

    /// Code point order (UTF-8 byte order is code point order).
    static func < (lhs: EdgeLabel, rhs: EdgeLabel) -> Bool {
        lhs.text.utf8.lexicographicallyPrecedes(rhs.text.utf8)
    }

    var description: String { text }
}

/// Orders text by code points (docs/storage-sync.md at 809106c0, Text is compared exactly), unlike `String`'s
/// `<`, which applies canonical equivalence.
func precedesInCodePointOrder(_ lhs: String, _ rhs: String) -> Bool {
    EdgeLabel(lhs) < EdgeLabel(rhs)
}

@dynamicMemberLookup
struct Node<Augmentation: Sendable>: Identifiable, Sendable {
    let id: NID
    let outgoing: [EdgeLabel: Set<NID>]
    let incoming: [EdgeLabel: Set<NID>]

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
            augmentation: newAugmentation
        )
    }

    func mapAugmentation<NewAugmentation>(_ transform: (Augmentation) throws -> NewAugmentation) rethrows -> Node<NewAugmentation> {
        Node<NewAugmentation>(
            id: id,
            outgoing: outgoing,
            incoming: incoming,
            augmentation: try transform(augmentation)
        )
    }

    func withoutAugmentation() -> Node<NoAugmentation> {
        self.withAugmentation(NoAugmentation())
    }
    
    var outgoingTransitions: [NodeTransition] {
        outgoing.flatMap { (transition, destinations) in
            destinations.map { NodeTransition(transition: transition.text, nid: $0) }
        }
    }

    var incomingTransitions: [NodeTransition] {
        incoming.flatMap { (transition, sources) in
            sources.map { NodeTransition(transition: transition.text, nid: $0) }
        }
    }
}
