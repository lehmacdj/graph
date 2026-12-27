//
//  TransitionKey.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/15/24.
//

struct TransitionKey: Hashable {
    let transition: NodeTransition
    let direction: Direction
    /// Where labels are texts, an edge can have a row among the tags and one among the backlinks.
    let isTag: Bool

    init(_ transition: NodeTransition, in section: NodeSection) {
        self.transition = transition
        direction = section.direction
        isTag = !section.tagNames.isEmpty
    }
}
