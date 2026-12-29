//
//  ThumbnailOrderTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/29/26.
//

import Foundation
import GraphLog
import GraphLogStore
@testable import Nodal
import Synchronization
import Testing
import UIKit

private typealias NID = Nodal.NID

/// Takes one of the places of a reader until `open` is called.
private struct Gate {
    private let gate = AsyncStream.makeStream(of: Void.self)
    private let held: Task<Void, any Error>

    /// Returns once it has the place.
    init(_ reader: DataReader) async {
        let (began, begin) = AsyncStream.makeStream(of: Void.self)
        held = Task { [stream = gate.stream] in
            try await reader.inTurn(place: -1) {
                begin.finish()
                for await _ in stream {}
            }
        }
        for await _ in began {}
    }

    func open() { gate.continuation.finish() }

    static func all(of reader: DataReader) async -> [Gate] {
        var gates: [Gate] = []
        for _ in 0..<reader.atOnce { gates.append(await Gate(reader)) }
        return gates
    }
}

/// Serialized, since two tests that each had some of the places of a reader would wait forever for the rest.
@Suite(.serialized) struct ThumbnailOrderTests {
    /// Whatever the order that they ask in. Only one place becomes free, so that they are read one by one. A row that has left the screen isn't read, however high it was.
    @Test func theHighestRowIsNext() async throws {
        let reader = DataReader(atOnce: 3)
        let gates = await Gate.all(of: reader)
        defer { gates.forEach { $0.open() } }
        let read = Mutex<[Int]>([])
        let rows = [3, 1, 0, 4, 2].map { place in
            (place, Task { try await reader.inTurn(place: place) { read.withLock { $0.append(place) } } })
        }
        try await eventually("the rows to wait") { await reader.waiting.count == rows.count }
        let (_, gone) = rows[2]
        gone.cancel()
        gates[0].open()
        for (place, row) in rows where place != 0 { try await row.value }
        await #expect(throws: CancellationError.self) { try await gone.value }
        #expect(read.withLock { $0 } == [1, 2, 3, 4])
    }

    private static let names: [EdgeLabel] = ["a", "b", "c", "d", "e"]

    /// A node with a link to a picture under each name.
    private func graph(ofNodeFiles: Bool) async throws -> (any GraphRepository, NID) {
        let directory = FileManager.default.temporaryDirectory
            .appending(path: "ThumbnailOrderTests-\(UUID().uuidString)")
        let picture = UIGraphicsImageRenderer(size: CGSize(width: 50, height: 50)).pngData {
            $0.fill(CGRect(x: 0, y: 0, width: 50, height: 50))
        }
        let parent = NID.random()
        let children = Self.names.map { (name: $0, nid: NID.random()) }
        if ofNodeFiles {
            try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
            let outgoing = Dictionary(uniqueKeysWithValues: children.map { ($0.name, Set([$0.nid])) })
            let nodes = [Node(id: parent, outgoing: outgoing, incoming: [:])]
                + children.map { Node(id: $0.nid, outgoing: [:], incoming: [$0.name: [parent]]) }
            for node in nodes {
                try JSONEncoder().encode(node).write(to: directory.appending(metaPathFor: node.id))
            }
            for child in children { try picture.write(to: directory.appending(dataPathFor: child.nid)) }
            return (
                try await FilesystemGraphRepository(
                    basePath: directory, filePresenterManager: FilePresenterManager.shared),
                parent
            )
        }
        let store = try await LogGraphRepository.createGraph(at: directory, options: .app)
        let repository = await LogGraphRepository(store: store)
        let content = try store.content(picture)
        for child in children {
            let (from, to) = (NodeID(parent.representation)!, NodeID(child.nid.representation)!)
            try await store.edit { try $0.insertEdge(from: from, .text(child.name.text), to: to) }
            try await store.edit { try $0.setData(content, of: to) }
        }
        return (repository, parent)
    }

    @MainActor @Test(arguments: [true, false]) func rowsAskWithTheirPlaces(ofNodeFiles: Bool) async throws {
        let (repository, parent) = try await graph(ofNodeFiles: ofNodeFiles)
        let vm = GraphRepositoryNodeVM(nid: parent, graphRepository: repository)
        let subscription = Task { await vm.subscribe() }
        defer { subscription.cancel() }
        try await eventually("the node") { vm.state.loaded != nil }
        let rows = try #require(vm.state.loaded).rows
        #expect(rows.map(\.transition.text) == Self.names.map(\.text))
        #expect(rows.map(\.place) == Array(rows.indices))

        let gates = await Gate.all(of: .thumbnails)
        defer { gates.forEach { $0.open() } }
        // as SwiftUI does
        let subscriptions = rows.reversed().map { row in Task { await row.subscribe() } }
        defer { subscriptions.forEach { $0.cancel() } }
        try await eventually("the rows to wait") {
            Set(await DataReader.thumbnails.waiting.map(\.place)).isSuperset(of: rows.indices)
        }
        gates.forEach { $0.open() }
        try await eventually("the thumbnails") {
            rows.allSatisfy { if case .loaded(.thumbnail(.loaded)) = $0.thumbnail { true } else { false } }
        }
    }

    @MainActor @Test func placesFollowTheSections() {
        func rows(_ section: NodeSection) -> [AnyTransitionVM] {
            [MockTransitionVM(section: section).eraseToAnyTransitionVM()]
        }
        let vm = GraphRepositoryNodeVM(nid: NID(fake: 1), graphRepository: MockGraphRepository())
        let state = NodeState(
            data: .noData, favoriteLinks: rows(.favorites), links: rows(.other), worseLinks: rows(.worse),
            backlinks: rows(.backlink), tags: rows(.tag(names: ["t"])))
        vm.state = .loaded(state)
        let shown = [state.favoriteLinks!, state.links, state.tags, state.backlinks, state.worseLinks!]
        #expect(shown.joined().map(\.place) == [0, 1, 2, 3, 4])
    }
}
