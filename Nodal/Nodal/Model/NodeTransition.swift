//
//  NodeTransition.swift
//  Nodal
//
//  Created by Devin Lehmacher on 11/2/24.
//

/// An edge seen from one of its endpoints.
struct NodeTransition: Identifiable, Hashable, Sendable {
    let transition: EdgeLabel
    let nid: NID

    var id: Self { self }
}
