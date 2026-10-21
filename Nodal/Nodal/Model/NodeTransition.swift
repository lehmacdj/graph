//
//  NodeTransition.swift
//  Nodal
//
//  Created by Devin Lehmacher on 11/2/24.
//

/// An edge seen from one of its endpoints. Its label is compared exactly (see ``EdgeLabel``).
struct NodeTransition: Identifiable, Hashable, Sendable {
    let transition: String
    let nid: NID

    var id: Self { self }

    static func == (lhs: NodeTransition, rhs: NodeTransition) -> Bool {
        EdgeLabel(lhs.transition) == EdgeLabel(rhs.transition) && lhs.nid == rhs.nid
    }

    func hash(into hasher: inout Hasher) {
        hasher.combine(EdgeLabel(transition))
        hasher.combine(nid)
    }
}
