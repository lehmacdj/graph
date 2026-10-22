//
//  GraphRepository.swift
//  Nodal
//
//  Created by Devin Lehmacher on 11/2/24.
//

import Foundation

/// Error used by ``GraphRepository.updates``
enum FetchDependencyError: Error {
    case cacheMiss
    /// This error isn't thrown by the closure passed to computeValue ever, but may be thrown by the computeValue closure to indicate that it doesn't have enough information to compute its value
    /// We could consider adding more info to this error or separating it from cacheMiss to make the types a bit stronger, this mostly exists so that you never have to write `throw .cacheMiss` in the implementation of a `computeValue` closure.
    case missingDependencies
}

protocol DependencyManager {
    func fetch<D: TypedDataNeed>(nid: NID, dataNeed: D) throws(FetchDependencyError) -> Node<D.Value>
    func fetch(nid: NID, untypedDataNeed: DataNeed) throws(FetchDependencyError) -> Node<UntypedDataValue>
}

typealias ComputeValueClosure<T> = @Sendable (DependencyManager) throws -> T

protocol UpdatesProvider<T>: Sendable {
    /// The type of value enumerated by the sequences returned
    associatedtype T

    associatedtype Result: AsyncSequence<T, Error> & Sendable

}

protocol GraphRepository: Actor {
    /// Create a new node with a random NID returning the newly generated NID.
    func createNewNode() async throws -> NID

    /// Acquire a stream of updates for a value computed by computeValue.
    ///
    /// `computeValue` is repeatedly called to discover dependencies.
    /// - Dependencies are updated every time a value is successfully returned by the `computeValue` closure.
    /// - You may catch thrown `FetchDependencyError`s. This can be useful to declare a dependency on several nodes at the same time instead of waiting for nodes to be fetched sequentially.
    /// - It is `computeValue`'s implementor's responsibility to make sure that the dependencies are stable enough to capture all data from the graph that is actually depended on. If you only use values returned by the closure and don't store them externally to the closure, this should be achieved for free.
    ///
    /// The sequence attempts to handle errors internally (e.g. by retrying) but when mitigations fail may throw an `Error` that describes why the subscription failed. This may be the first returned result if something is really broken.
    func updates<T: Sendable>(computeValue: @escaping ComputeValueClosure<T>) -> sending any AsyncSequence<T, Error>

    func deleteNode(withId id: NID) async throws

    func insertEdge(from: NID, to: NID, via transition: String) async throws
    func deleteEdge(from: NID, to: NID, via transition: String) async throws

    /// Puts `child` in `parent`'s `list` (`included`), or takes it out of every note of the list.
    func set(_ child: NID, of parent: NID, in list: ChildList, included: Bool) async throws

    /// Tags the node with `tag` (normalized to NFC), as the CLI's `tag #tag node` does.
    func addTag(_ tag: String, to nid: NID) async throws

    /// Asks again for the node's data after it was unavailable (``DataUpdate/unavailable(url:_:)``),
    /// for example after a download failed.
    func retryData(of nid: NID) async
}

extension GraphRepository {
    func retryData(of nid: NID) async {}
}

/// A list that sets some of a node's children apart. The node links to a note with the list's
/// label, and the note links to each child in the list: with `""` when the app writes it, though
/// any label counts. Two devices may each create a note for the same node, so a node may have
/// several notes of one list: the list is the union of their links.
enum ChildList: String, Sendable, CaseIterable {
    case favorites
    case worse

    var label: EdgeLabel { EdgeLabel(rawValue) }
}
