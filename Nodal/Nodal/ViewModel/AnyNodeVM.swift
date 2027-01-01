//
//  AnyNodeVM.swift
//  Nodal
//
//  Created by Devin Lehmacher on 7/30/23.
//

import Combine
import Foundation
import GraphLogStore

@Observable final class AnyNodeVM: NodeVM {
    init(erasing underlying: NodeVM) {
        self.underlying = underlying
    }

    private var underlying: any NodeVM

    var state: Loading<NodeState> {
        get { underlying.state }
    }

    var sortOrder: NodeSortOrder {
        get { underlying.sortOrder }
        set { underlying.sortOrder = newValue }
    }

    var nid: NID {
        get { underlying.nid }
    }

    func subscribe() async {
        await underlying.subscribe()
    }

    func reload() async {
        await underlying.reload()
    }

    func addTag(_ tag: String) async throws {
        try await underlying.addTag(tag)
    }

    func tagUpdates(
        where isWanted: @escaping @Sendable (EdgeLabel) -> Bool
    ) async -> any AsyncSequence<FoundTags, Error> {
        await underlying.tagUpdates(where: isWanted)
    }

    func retryData(at url: URL) async {
        await underlying.retryData(at: url)
    }

    var isEditable: Bool { underlying.isEditable }

    func dataFile() async throws -> URL {
        try await underlying.dataFile()
    }

    func dataDescription() async -> DataDescription? {
        await underlying.dataDescription()
    }

    func keep(_ version: DataConflict.Version, in conflict: DataConflict) async throws {
        try await underlying.keep(version, in: conflict)
    }

    func keepAll(in conflict: DataConflict) async throws {
        try await underlying.keepAll(in: conflict)
    }

    func dataUpdates(
        of version: DataConflict.Version, downloading: Bool
    ) async -> AsyncStream<Loading<LocalData>> {
        await underlying.dataUpdates(of: version, downloading: downloading)
    }

    func edgesDeleted() async throws -> DeletedEdges {
        try await underlying.edgesDeleted()
    }

    func forceRemove() async throws {
        try await underlying.forceRemove()
    }
}

extension NodeVM {
    func eraseToAnyNodeVM() -> AnyNodeVM {
        return AnyNodeVM(erasing: self)
    }
}
