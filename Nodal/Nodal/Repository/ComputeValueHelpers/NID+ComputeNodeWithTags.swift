//
//  NID+ComputeNodeWithTags.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/26/25.
//

import Algorithms
import Foundation

struct TagsAugmentation {
    /// The tag nodes that the node is in, each with its names, compared exactly (see ``EdgeLabel``).
    let tagNodes: [NID: Set<EdgeLabel>]

    /// Tag nodes with the same name (created concurrently) are one tag.
    var tags: Set<EdgeLabel> { tagNodes.values.unioned() }
}

extension NID {
    func computeNodeWithTags(dependencyManager: DependencyManager) throws(FetchDependencyError) -> Node<TagsAugmentation> {
        let node = try dependencyManager.fetch(nid: self, dataNeed: .dataNotNeeded)
        let tagsNode = try dependencyManager.fetch(nid: NID.tags, dataNeed: .dataNotNeeded)

        let incomingNids = node.incoming.filter(\.key.isMembership).flatMap(\.value).to(Set.init)
        var tagNodes: [NID: Set<EdgeLabel>] = [:]
        for (name, nids) in tagsNode.outgoing {
            for nid in nids where incomingNids.contains(nid) { tagNodes[nid, default: []].insert(name) }
        }

        return node.withAugmentation(TagsAugmentation(tagNodes: tagNodes))
    }
}
