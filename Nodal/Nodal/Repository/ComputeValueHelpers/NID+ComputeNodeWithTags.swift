//
//  NID+ComputeNodeWithTags.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/26/25.
//

import Algorithms
import Foundation

struct TagsAugmentation {
    /// The names of the node's tags, compared exactly (see ``EdgeLabel``).
    let tags: Set<EdgeLabel>
}

extension NID {
    func computeNodeWithTags(dependencyManager: DependencyManager) throws(FetchDependencyError) -> Node<TagsAugmentation> {
        let node = try dependencyManager.fetch(nid: self, dataNeed: .dataNotNeeded)
        let tagsNode = try dependencyManager.fetch(nid: NID.tags, dataNeed: .dataNotNeeded)

        let incomingNids = node.incoming.flatMap(\.value).to(Set.init)
        let tags = tagsNode
            .outgoingTransitions
            .filter { transition in incomingNids.contains(transition.nid) }
            // tag nodes with the same name (created concurrently) are one tag
            .map { transition in EdgeLabel(transition.transition) }
            .to(Set.init)

        return node.withAugmentation(TagsAugmentation(tags: tags))
    }
}
