//
//  GraphRepositoryNodeVM.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/15/24.
//

import Foundation
import AsyncAlgorithms
import GraphLogStore

@Observable
final class GraphRepositoryNodeVM: NodeVM {
    private let graphRepository: GraphRepository
    let nid: NID

    init(nid: NID, graphRepository: GraphRepository) {
        self.nid = nid
        self.graphRepository = graphRepository
    }

    var state: Loading<NodeState> = .idle {
        didSet {
            for (place, row) in (state.loaded?.rows ?? []).enumerated() { row.place = place }
        }
    }

    var isSubscribed = false

    func subscribe() async {
        await withPushLogContext("NodeVM(\(nid)).subscribe", operation: _subscribe)
    }

    func _subscribe() async {
        guard !isSubscribed else {
            // guaranteeing that there is only one process executing subscribe makes it easier to reason about
            logWarn("duplicate subscribe call")
            return
        }
        logDebug("beginning subscription")
        isSubscribed = true
        defer {
            logDebug("ending subscription")
            isSubscribed = false
            switch state {
            case .loading: state = .idle
            default: break
            }
        }
        switch state {
        case .idle: state = .loading
        case .failed: return
        case .loaded, .loading: break
        }

        do {
            let updatesSequence = await graphRepository.updates(computeValue: nid.computeNodeForVM(sortOrder: sortOrder))
            logInfo("starting to listen to updates")
            for try await value in updatesSequence {
                func rows(_ links: [(NodeTransition, Loading<Date?>)], _ section: NodeSection) -> [AnyTransitionVM] {
                    sortOrder.sorted(links) { ($0.0.transition, $0.1) }
                        .map { getTransitionVM(transition: $0.0, timestamp: $0.1, configuredForSection: section) }
                }
                state = .loaded(NodeState(
                    data: value.data,
                    favoriteLinks: rows(value.favoriteLinks, .favorites),
                    links: rows(value.otherLinks, .other),
                    worseLinks: rows(value.worseLinks, .worse),
                    backlinks: rows(value.backlinks, .backlink),
                    tags: value.tags.map {
                        getTransitionVM(
                            transition: $0.link, timestamp: $0.timestamp,
                            configuredForSection: .tag(names: $0.names))
                    },
                    conflict: value.facts?.conflict,
                    nameConflicts: value.facts?.nameConflicts ?? [],
                    isReappearedStub: value.facts?.isReappearedStub ?? false,
                    isDeleted: value.facts?.isDeleted ?? false
                ))
                endTransitionVMsGeneration()
            }
            logDebug("exited update loop (Task.isCancelled=\(Task.isCancelled))")
        } catch {
            logError(error)
            state = .failed(error)
        }
    }

    private var transitionVMsPrevious = [TransitionKey: GraphRepositoryTransitionVM]()
    private var transitionVMs = [TransitionKey: GraphRepositoryTransitionVM]()

    var sortOrder: NodeSortOrder = .transitionThenTimestamp(timestampOrder: .newerFirst) {
        didSet {
            guard let currentState = state.loaded else { return }
            func sorted(_ rows: [AnyTransitionVM]) -> [AnyTransitionVM] {
                sortOrder.sorted(rows) { ($0.transition, $0.timestamp) }
            }
            state = .loaded(NodeState(
                data: currentState.data,
                favoriteLinks: currentState.favoriteLinks.map(sorted),
                links: sorted(currentState.links),
                worseLinks: currentState.worseLinks.map(sorted),
                backlinks: sorted(currentState.backlinks),
                tags: currentState.tags,
                conflict: currentState.conflict,
                nameConflicts: currentState.nameConflicts,
                isReappearedStub: currentState.isReappearedStub,
                isDeleted: currentState.isDeleted
            ))
        }
    }

    /// Mark that we are done creating transition VMs for an update cycle
    private func endTransitionVMsGeneration() {
        transitionVMsPrevious = transitionVMs
        transitionVMs = [:]
    }

    private func getTransitionVM(
        transition: NodeTransition,
        timestamp: Loading<Date?>,
        configuredForSection section: NodeSection
    ) -> AnyTransitionVM {
        let key = TransitionKey(transition, in: section)
        if let vm = transitionVMsPrevious[key] {
            vm.configureForSection(section)
            vm.timestamp = timestamp
            transitionVMs[key] = vm
            return vm.eraseToAnyTransitionVM()
        } else {
            let vm = GraphRepositoryTransitionVM(
                graphRepository: graphRepository,
                sourceNid: nid,
                transition: transition,
                timestamp: timestamp,
                configuredForSection: section
            )
            transitionVMs[key] = vm
            return vm.eraseToAnyTransitionVM()
        }
    }

    func reload() async {
        // not sure if reload is actually necessary if I manage to make the auto-refresh reliable enough
        // maybe I can let this reload even failed nodes?
    }

    func tagUpdates(
        where isWanted: @escaping @Sendable (EdgeLabel) -> Bool
    ) async -> any AsyncSequence<FoundTags, Error> {
        await graphRepository.tagUpdates(where: isWanted)
    }

    func retryData(at url: URL) async {
        await graphRepository.retryData(of: nid, at: url)
    }

    var isEditable: Bool { graphRepository.isEditable }

    func dataFile() async throws -> URL {
        try await graphRepository.dataFile(of: nid)
    }

    func dataDescription() async -> DataDescription? {
        do {
            return try await graphRepository.dataDescription(of: nid)
        } catch {
            logError("can't read what the data of \(nid) is: \(describe(error))")
            return nil
        }
    }

    func keep(_ version: DataConflict.Version, in conflict: DataConflict) async throws {
        try await graphRepository.keep(version, in: conflict)
    }

    func keepAll(in conflict: DataConflict) async throws {
        try await graphRepository.keepAll(in: conflict)
    }

    func dataUpdates(
        of version: DataConflict.Version, downloading: Bool
    ) async -> AsyncStream<Loading<LocalData>> {
        await graphRepository.dataUpdates(of: version, downloading: downloading)
    }

    func edgesDeleted() async throws -> DeletedEdges {
        try await graphRepository.edgesDeleted(with: nid)
    }

    /// Deletes the node with all of its edges and its data.
    func forceRemove() async throws {
        do {
            try await graphRepository.deleteNode(withId: nid)
        } catch {
            logError("failed to delete \(nid): \(error)")
            throw error
        }
    }

    func addTag(_ tag: String) async throws {
        try await graphRepository.addTag(tag, to: nid)
    }
}

fileprivate struct NodeStateAugmentation: Sendable {
    let data: NeededData
    let favoriteLinks: [(NodeTransition, Loading<Date?>)]
    let worseLinks: [(NodeTransition, Loading<Date?>)]
    let backlinks: [(NodeTransition, Loading<Date?>)]
    let otherLinks: [(NodeTransition, Loading<Date?>)]
    /// By name, and then by node.
    let tags: [(names: [EdgeLabel], link: NodeTransition, timestamp: Loading<Date?>)]
}

private extension NID {
    func computeNodeForVM(sortOrder: NodeSortOrder) -> @Sendable (_ dependencyManager: DependencyManager) throws -> Node<NodeStateAugmentation> {
        { dependencyManager in
            try self._computeNodeForVM(sortOrder: sortOrder, dependencyManager)
        }
    }

    private func _computeNodeForVM(sortOrder: NodeSortOrder, _ dependencyManager: DependencyManager) throws(FetchDependencyError) -> Node<NodeStateAugmentation> {
        // avoid fetching data at first even though we unconditionally render it to start fetching metadata sooner
        let node = try dependencyManager.fetch(nid: self, dataNeed: .dataNotNeeded)

        // the union of what every list node of the list links to (see ``ChildList``)
        func members(of list: ChildList) -> Set<NID> {
            node.outgoing.filter { list.isLabel($0.key) }.values.unioned()
                // probably letting node render even if these aren't up to date/resolved is best
                // if not, we could throw later after discovering as many dependencies as we can
                .compactMap { try? dependencyManager.fetch(nid: $0, dataNeed: .dataNotNeeded) }
                .flatMap { $0.outgoing.filter(\.key.isMembership).values }
                .unioned()
        }
        let favoritesNids = members(of: .favorites)
        let worseNids = members(of: .worse)
        // a node that can't be read (its node file is missing, say) has no timestamp: waiting for
        // it would never end
        func timestamp(of nid: NID) -> Loading<Date?> {
            if let facts = node.facts { return .loaded(facts.neighborsModified[nid]) }
            do {
                return .loaded(try nid.computeNodeWithTimestamp(dependencyManager: dependencyManager).timestamp)
            } catch FetchDependencyError.unavailable {
                return .loaded(nil)
            } catch {
                return .loading
            }
        }
        let links = node
            .outgoingTransitions
            .map { transition in (transition, timestamp(of: transition.nid)) }
        let tagNodes = try self.computeNodeWithTags(dependencyManager: dependencyManager).tagNodes
        func isTag(_ link: NodeTransition) -> Bool { link.transition.isMembership && tagNodes[link.nid] != nil }
        let backlinks = node
            .incomingTransitions
            .filter { !(isTag($0) && $0.transition.isMemberLabel) }
            .map { transition in (transition, timestamp(of: transition.nid)) }
        let tags = node
            .incomingTransitions
            .filter(isTag)
            .map { link in
                (names: tagNodes[link.nid]!.sorted(), link: link, timestamp: timestamp(of: link.nid))
            }
            .sorted { a, b in
                a.names == b.names
                    ? (a.link.nid.representation, a.link.transition) < (b.link.nid.representation, b.link.transition)
                    : a.names.lexicographicallyPrecedes(b.names)
            }
        let data = try dependencyManager
            .fetch(nid: self, dataNeed: .needDataEvenIfRemote)
            .data

        // make sure that we can uniquely sort based on the data we have, otherwise transitions jump around wildly
        let favoriteLinks = links.filter { favoritesNids.contains($0.0.nid) }
        let worseLinks = links.filter { worseNids.contains($0.0.nid) }
        let otherLinks = links.filter { !favoritesNids.contains($0.0.nid) && !worseNids.contains($0.0.nid) }
        guard sortOrder.isSufficientForCompleteSort(links: otherLinks)
                && sortOrder.isSufficientForCompleteSort(links: favoriteLinks)
                && sortOrder.isSufficientForCompleteSort(links: worseLinks)
                && sortOrder.isSufficientForCompleteSort(links: backlinks)
        else {
            throw .missingDependencies
        }

        return node.withAugmentation(
            NodeStateAugmentation(
                data: data,
                favoriteLinks: favoriteLinks,
                worseLinks: worseLinks,
                backlinks: backlinks,
                otherLinks: otherLinks,
                tags: tags
            )
        )
    }
}

extension NodeSortOrder {
    /// The links in this order. Those whose time isn't known count as the oldest.
    func sorted<Link>(
        _ links: [Link], by key: (Link) -> (label: EdgeLabel, time: Loading<Date?>)
    ) -> [Link] {
        // a node can have thousands of links, but few labels, which take long to compare
        let keys = links.map(key)
        let labels = Set(keys.map(\.label)).sorted()
        let ranks = Dictionary(uniqueKeysWithValues: zip(labels, labels.indices))
        let places = keys.map { key in
            (rank: ranks[key.label]!, time: key.time.loaded.flatMap { $0 } ?? .distantPast)
        }
        return links.indices.sorted { isPlace(places[$0], before: places[$1]) }.map { links[$0] }
    }

    private func isPlace(_ a: (rank: Int, time: Date), before b: (rank: Int, time: Date)) -> Bool {
        switch self {
        case .transitionThenTimestamp(let order):
            a.rank == b.rank ? order.isTime(a.time, before: b.time) : a.rank < b.rank
        case .timestampThenTransition(let order):
            a.time == b.time ? a.rank < b.rank : order.isTime(a.time, before: b.time)
        }
    }

    fileprivate func isSufficientForCompleteSort(links: [(NodeTransition, Loading<Date?>)]) -> Bool {
        let uniqueTransitions = links
            .map { $0.0.transition }
            .frequencies()
            .filter { $0.value == 1 }
            .keys
        return switch self {
        case .timestampThenTransition:
            true
        case .transitionThenTimestamp:
            links.allSatisfy { link in uniqueTransitions.contains(link.0.transition) || link.1.isLoaded }
        }
    }
}

private extension NodeSortOrder.TimestampOrder {
    func isTime(_ a: Date, before b: Date) -> Bool {
        switch self {
        case .newerFirst: a > b
        case .olderFirst: a < b
        }
    }
}
