//
//  MockGraphRepository.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 9/10/26.
//

@testable import Nodal
import Foundation
import GraphLogStore

/// A ``GraphRepository`` that serves a single node with test-controlled data.
///
/// Every subscription created by ``updates(computeValue:)`` gets one value, and
/// records the ``DataNeed`` that the compute closure asked for so tests can tell
/// `.wantDataIfLocal` subscriptions apart from `.needDataEvenIfRemote` ones.
actor MockGraphRepository: GraphRepository {
    /// What a `.wantDataIfLocal` fetch sees.
    private let localData: LocalDataValue

    /// What a `.needDataEvenIfRemote` fetch sees, i.e. what downloading yields.
    private let downloadedData: DataWithURL?

    init(
        localData: LocalDataValue = .noData,
        downloadedData: DataWithURL? = nil
    ) {
        self.localData = localData
        self.downloadedData = downloadedData
    }

    /// Data needs requested by compute closures, oldest first.
    private(set) var requestedDataNeeds: [DataNeed] = []

    func updates<T: Sendable>(
        computeValue: @escaping ComputeValueClosure<T>
    ) -> sending any AsyncSequence<T, Error> {
        let (stream, continuation) = AsyncThrowingStream<T, Error>.makeStream()
        // a compute closure that can't satisfy its dependencies just doesn't
        // produce a value yet, which is what the real repository does too
        if let value = try? computeValue(makeDependencyManager()) {
            continuation.yield(value)
        }
        return stream
    }

    private func makeDependencyManager() -> DependencyManager {
        RecordingDependencyManager(
            localData: localData,
            downloadedData: downloadedData
        ) { [self] dataNeed in
            requestedDataNeeds.append(dataNeed)
        }
    }

    // MARK: unused by these tests

    func deleteNode(withId id: NID) async throws {}
    func edgesDeleted(with nid: NID) async throws -> DeletedEdges { DeletedEdges(ofNode: 0, labelled: 0) }
    nonisolated var isEditable: Bool { false }
    func deleteEdge(from: NID, to: NID, via transition: EdgeLabel, evenIfLost: Bool) async throws {}
    func set(_ child: NID, of parent: NID, in list: ChildList, included: Bool) async throws {}
    func addTag(_ tag: String, to nid: NID) async throws {}
    func removeTag(_ tag: EdgeLabel, from nid: NID, evenIfLost: Bool) async throws {}
    func dataFile(of nid: NID) async throws -> URL { URL(filePath: nid.dataPath) }
}

/// Serves an empty node for every NID, with the mock's data as its data.
private struct RecordingDependencyManager: DependencyManager {
    let localData: LocalDataValue
    let downloadedData: DataWithURL?
    let record: (DataNeed) -> Void

    func fetch<D: TypedDataNeed>(
        nid: NID,
        dataNeed: D
    ) throws(FetchDependencyError) -> Node<D.Value> {
        record(dataNeed.untyped)
        guard let value = dataNeed.coerceValue(coerce(dataNeed.untyped)) else {
            throw .cacheMiss
        }
        return node(nid: nid, augmentation: value)
    }

    func fetch(
        nid: NID,
        untypedDataNeed: DataNeed
    ) throws(FetchDependencyError) -> Node<UntypedDataValue> {
        record(untypedDataNeed)
        return node(nid: nid, augmentation: coerce(untypedDataNeed))
    }

    /// Narrow the mock's data down to what `dataNeed` actually asked for.
    private func coerce(_ dataNeed: DataNeed) -> UntypedDataValue {
        switch dataNeed {
        case .dataNotNeeded:
            .dataNotChecked
        case .wantDataIfLocal:
            .dataIfLocal(localData)
        case .needDataEvenIfRemote:
            .data(downloadedData.map { .loaded($0) } ?? .noData)
        }
    }

    private func node<A>(nid: NID, augmentation: A) -> Node<A> {
        Node(id: nid, outgoing: [:], incoming: [:], facts: nil, augmentation: augmentation)
    }
}
