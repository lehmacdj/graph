//
//  GraphRepository.swift
//  Nodal
//
//  Created by Devin Lehmacher on 11/2/24.
//

import Foundation
import GraphLog
import GraphLogStore

/// Error used by ``GraphRepository.updates``
enum FetchDependencyError: Error {
    case cacheMiss
    /// This error isn't thrown by the closure passed to computeValue ever, but may be thrown by the computeValue closure to indicate that it doesn't have enough information to compute its value
    /// We could consider adding more info to this error or separating it from cacheMiss to make the types a bit stronger, this mostly exists so that you never have to write `throw .cacheMiss` in the implementation of a `computeValue` closure.
    case missingDependencies
    /// The node can't be read (its node file is missing or damaged, say), and no update will come
    /// for it. A `computeValue` closure may catch it to go on without the node; if it doesn't,
    /// the sequence throws ``DependencyUnavailable``.
    case unavailable(NID)
}

/// A node that a value depends on can't be read.
struct DependencyUnavailable: LocalizedError, CustomStringConvertible {
    let nid: NID
    let underlying: (any Error)?

    var description: String {
        "The node \(nid) can't be read" + (underlying.map { ": \($0)" } ?? "") + " (DependencyUnavailable)"
    }

    var errorDescription: String? { description }
}

protocol DependencyManager {
    func fetch<D: TypedDataNeed>(nid: NID, dataNeed: D) throws(FetchDependencyError) -> Node<D.Value>
    func fetch(nid: NID, untypedDataNeed: DataNeed) throws(FetchDependencyError) -> Node<UntypedDataValue>
}

typealias ComputeValueClosure<T> = @Sendable (DependencyManager) throws -> T

protocol GraphRepository: Actor {
    /// Acquire a stream of updates for a value computed by computeValue.
    ///
    /// `computeValue` is repeatedly called to discover dependencies.
    /// - Dependencies are updated every time a value is successfully returned by the `computeValue` closure.
    /// - You may catch thrown `FetchDependencyError`s. This can be useful to declare a dependency on several nodes at the same time instead of waiting for nodes to be fetched sequentially.
    /// - It is `computeValue`'s implementor's responsibility to make sure that the dependencies are stable enough to capture all data from the graph that is actually depended on. If you only use values returned by the closure and don't store them externally to the closure, this should be achieved for free.
    ///
    /// The sequence attempts to handle errors internally (e.g. by retrying) but when mitigations fail may throw an `Error` that describes why the subscription failed. This may be the first returned result if something is really broken.
    func updates<T: Sendable>(computeValue: @escaping ComputeValueClosure<T>) -> sending any AsyncSequence<T, Error>

    /// What a link to the node shows of it, whenever that changes.
    func linkedNodeUpdates(for nid: NID) -> sending any AsyncSequence<LinkedNode, Error>

    /// The node's data, whenever that changes. The same can come again.
    func dataUpdates(for nid: NID, _ need: DataNeed) -> sending any AsyncSequence<UntypedDataValue, Error>

    func deleteNode(withId id: NID) async throws

    /// What ``deleteNode(withId:)`` would delete along with the node, for the user to know before.
    /// Throws if it would refuse.
    func edgesDeleted(with nid: NID) async throws -> DeletedEdges

    /// Whether the app can edit this kind of graph. If not, other programs edit its files, and
    /// ``dataFile(of:)`` is the node's own one.
    nonisolated var isEditable: Bool { get }

    /// Throws ``GraphEditError/wouldBeLost(_:)`` and changes nothing if this takes away the last way to
    /// `to`, unless `evenIfLost`. Without a link left, `to` also leaves `from`'s lists.
    func deleteEdge(from: NID, to: NID, via transition: EdgeLabel, evenIfLost: Bool) async throws

    /// Puts `child` in `parent`'s `list` (`included`), or takes it out of every list node of the
    /// list. Only a child of `parent` is put in: debug builds assert it.
    func set(_ child: NID, of parent: NID, in list: ChildList, included: Bool) async throws

    /// Tags the node with `tag` (without leading and trailing white space, normalized to NFC), as
    /// the CLI's `tag #tag node` does.
    func addTag(_ tag: String, to nid: NID) async throws

    /// Takes a tag away. `evenIfLost` is as in ``deleteEdge(from:to:via:evenIfLost:)``.
    func removeTag(_ tag: EdgeLabel, from nid: NID, evenIfLost: Bool) async throws

    /// Asks again for the node's data after it was unavailable (``DataUpdate/unavailable(url:_:)``),
    /// for example after a download failed, or for data that is ``DataUpdate/offered(url:size:)``. A
    /// download goes on when nobody looks at the node any more.
    /// - Parameter url: of the data that this was said of. Other data is only looked at again.
    func retryData(of nid: NID, at url: URL) async

    /// A file with the node's data for other programs. In a graph that ``isEditable``, it is a copy that
    /// can't be written, so that nobody believes that saving there changes the graph.
    func dataFile(of nid: NID) async throws -> URL

    /// Nil if the node has no data, or data in conflict, or if the graph says nothing of it.
    func dataDescription(of nid: NID) async throws -> DataDescription?

    // MARK: Data in conflict

    /// Keeps one version. One that isn't in `conflict`, which the user hasn't seen, stays.
    func keep(_ version: DataConflict.Version, in conflict: DataConflict) async throws

    /// Gives each version that isn't a deletion a node of its own, as the CLI's `split` does.
    func keepAll(in conflict: DataConflict) async throws

    /// The version's data, or where getting it stands each time that changes, until it is here.
    /// Without `downloading`, data that isn't on this device is `idle`, and nothing asks for it.
    func dataUpdates(of version: DataConflict.Version, downloading: Bool) async -> AsyncStream<Loading<LocalData>>
}

/// Only graphs whose labels are nodes keep versions, so nothing asks other graphs for them.
struct NoVersions: LocalizedError, CustomStringConvertible {
    var description: String { "This graph keeps no versions of a node's data (no-versions)" }
    var errorDescription: String? { description }
}

extension AsyncStream<Loading<LocalData>> {
    static var noVersions: Self {
        Self {
            $0.yield(.failed(NoVersions()))
            $0.finish()
        }
    }
}

extension GraphRepository {
    func linkedNodeUpdates(for nid: NID) -> sending any AsyncSequence<LinkedNode, Error> {
        updates { dependencyManager in
            let node = try nid.computeNodeWithTags(dependencyManager: dependencyManager)
            return LinkedNode(
                tags: node.tags, isInConflict: node.facts?.conflict != nil,
                isReappearedStub: node.facts?.isReappearedStub ?? false)
        }
    }

    /// Of every node that has a tag which `isWanted`, those tags, whenever that changes. It reads only
    /// these tags with their members, so for many nodes it takes far fewer reads than asking each node.
    func tagUpdates(
        where isWanted: @escaping @Sendable (EdgeLabel) -> Bool
    ) -> sending any AsyncSequence<FoundTags, Error> {
        updates { dependencyManager in
            var tags: [NID: Set<EdgeLabel>] = [:]
            var (isComplete, isWaiting) = (true, false)
            for (name, tagNodes) in try dependencyManager.fetch(nid: .tags, dataNeed: .dataNotNeeded).outgoing
            where isWanted(name) {
                for tagNode in tagNodes {
                    do {
                        let members = try dependencyManager.fetch(nid: tagNode, dataNeed: .dataNotNeeded)
                            .outgoing.filter(\.key.isMembership).values.joined()
                        for member in members { tags[member, default: []].insert(name) }
                    } catch FetchDependencyError.unavailable {
                        // no update will come for it
                        isComplete = false
                    } catch {
                        // all are asked for at once
                        isWaiting = true
                    }
                }
            }
            if isWaiting { throw FetchDependencyError.missingDependencies }
            return FoundTags(tags: tags, isComplete: isComplete)
        }
    }

    func dataUpdates(for nid: NID, _ need: DataNeed) -> sending any AsyncSequence<UntypedDataValue, Error> {
        updates { try $0.fetch(nid: nid, untypedDataNeed: need).data }
    }

    func retryData(of nid: NID, at url: URL) async {}

    func dataDescription(of nid: NID) async throws -> DataDescription? { nil }

    func keep(_ version: DataConflict.Version, in conflict: DataConflict) async throws {
        throw NoVersions()
    }

    func keepAll(in conflict: DataConflict) async throws { throw NoVersions() }

    func dataUpdates(
        of version: DataConflict.Version, downloading: Bool
    ) async -> AsyncStream<Loading<LocalData>> { .noVersions }
}

/// See ``GraphRepository/tagUpdates(where:)``.
struct FoundTags: Sendable {
    let tags: [NID: Set<EdgeLabel>]
    /// Whether every tag could be read.
    let isComplete: Bool
}

/// A list that sets some of a node's children apart. The node links to a list node with the
/// list's label, and the list node links to each child in the list: with the member label, or `""`
/// where labels are texts (and there any label counts). Two devices may each create a list node for the same node, so a
/// node may have several list nodes of one list: the list is the union of their links.
enum ChildList: String, Sendable, CaseIterable {
    case favorites
    case worse

    /// The label where labels are nodes.
    var labelNode: NodeID {
        switch self {
        case .favorites: GraphLogStore.SystemNodes.favorites
        case .worse: GraphLogStore.SystemNodes.worse
        }
    }

    func isLabel(_ label: EdgeLabel) -> Bool {
        label.identity == nil ? label == EdgeLabel(rawValue) : label.identity == .node(labelNode)
    }
}
