//
//  ProductionGraphRepository.swift
//  Nodal
//
//  Created by Devin Lehmacher on 11/4/24.
//

import Foundation

actor FilesystemGraphRepository: GraphRepository, NodeUpdatesSource {
    private let basePath: URL
    private let filePresenterManager: FilePresenterManager

    init(basePath: URL, filePresenterManager: FilePresenterManager) async throws {
        self.basePath = basePath
        self.filePresenterManager = filePresenterManager
        metadataCache = ConcurrentCache(
            create: { [filePresenterManager] nid in
                let presenter = NodeMetadataPresenter(url: basePath.appending(metaPathFor: nid))
                await filePresenterManager.add(presenter)
                return presenter
            },
            destroy: { [filePresenterManager] (_, presenter) in
                await filePresenterManager.remove(presenter)
            },
            logContext: "metadataCache"
        )
        dataCache = ConcurrentCache(
            create: { [filePresenterManager] nid in
                let presenter = DataFilePresenter(url: basePath.appending(dataPathFor: nid))
                await filePresenterManager.add(presenter)
                return presenter
            },
            destroy: { [filePresenterManager] (_, presenter) in
                await filePresenterManager.remove(presenter)
            },
            logContext: "dataCache"
        )
        try await initSystemNodes()
    }

    struct FailedToInitSystemNodes: Error {
        let nodes: Set<NID>
    }

    private func initSystemNodes() async throws {
        for node in SystemNodes.allCases {
            _ = try await createNode(with: node.nid)
        }
    }

    // MARK: GraphRepository

    private func createNode(with nid: NID) async throws -> Bool {
        let newMeta = Node(id: nid, outgoing: [:], incoming: [:])
        let data: Data = try JSONEncoder().encode(newMeta)
        let metaPath = basePath.appending(metaPathFor: nid)
        do {
            try data.write(to: metaPath, options: .withoutOverwriting)
            return true
        } catch {
            let nsError = error as NSError
            if nsError.domain == NSCocoaErrorDomain && nsError.code == NSFileWriteFileExistsError {
                return false
            } else {
                throw error
            }
        }
    }

    struct NodeAlreadyExists: Error {
        let nid: NID
    }

    func createNewNode() async throws -> NID {
        let nid = NID.random()
        guard try await createNode(with: nid) else {
            throw NodeAlreadyExists(nid: nid)
        }
        return nid
    }

    func updates<T: Sendable>(computeValue: @escaping ComputeValueClosure<T>) -> sending any AsyncSequence<T, Error> {
        DependencyTrackingUpdates<T>(source: self, computeValue: computeValue)
    }

    func deleteNode(withId id: NID) async {
        logError("unimplemented")
    }

    func insertEdge(from: NID, to: NID, via transition: String) async {
        logError("unimplemented")
    }

    nonisolated var canRemoveLinks: Bool { false }

    func deleteEdge(from: NID, to: NID, via transition: EdgeLabel, evenIfLost: Bool) async throws {
        throw ReadOnly()
    }

    struct ReadOnly: LocalizedError, CustomStringConvertible {
        var description: String {
            "The app can't edit a graph stored as node files; edit it with the CLI (NodeFilesReadOnly)"
        }

        var errorDescription: String? { description }
    }

    func set(_ child: NID, of parent: NID, in list: ChildList, included: Bool) async throws {
        throw ReadOnly()
    }

    func addTag(_ tag: String, to nid: NID) async throws {
        throw ReadOnly()
    }

    func removeTag(_ tag: EdgeLabel, from nid: NID, evenIfLost: Bool) async throws {
        throw ReadOnly()
    }

    /// The file itself, which is made to be edited.
    func dataFile(of nid: NID) async throws -> URL { basePath.appending(dataPathFor: nid) }

    // MARK: NodeUpdatesSource

    private var metadataCache: ConcurrentCache<NID, NodeMetadataPresenter>

    func metadataUpdates(for nid: NID) async throws -> sending NodeUpdates<Node<NoAugmentation>> {
        let (cacheEntry, presenter) = try await metadataCache.getOrCreate(nid)
        return NodeUpdates(keepAlive: cacheEntry, values: eraseFailure(await presenter.getUpdates()))
    }

    private var dataCache: ConcurrentCache<NID, DataFilePresenter>

    func dataAvailabilityUpdates(for nid: NID) async throws -> sending NodeUpdates<DataAvailability> {
        let (cacheEntry, presenter) = try await dataCache.getOrCreate(nid)
        return NodeUpdates(
            keepAlive: cacheEntry,
            values: eraseFailure(await presenter.getDataAvailabilityUpdates())
        )
    }

    func dataUpdates(for nid: NID) async throws -> sending NodeUpdates<DataUpdate> {
        let (cacheEntry, presenter) = try await dataCache.getOrCreate(nid)
        // the URL of the presenter's file, which its data availability names too
        let url = basePath.appending(dataPathFor: nid)
        return NodeUpdates(keepAlive: cacheEntry, values: Self.content(await presenter.getDataUpdates(), url: url))
    }

    private static func content(
        _ data: some AsyncSequence<LocalData, DataFilePresenter.FileError>,
        url: URL
    ) -> any AsyncSequence<DataUpdate, any Error> {
        eraseFailure(data.map { DataUpdate.content($0, url: url) })
    }
}
