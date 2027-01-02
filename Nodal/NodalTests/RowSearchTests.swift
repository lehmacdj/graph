//
//  RowSearchTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 1/1/27.
//

import Foundation
import GraphLog
import GraphLogStore
import GraphStore
@testable import Nodal
import SwiftUI
import Testing
import UIKit

/// GraphStore has a `NID` of its own (text helpers); these tests mean the app's.
private typealias NID = Nodal.NID

@MainActor private func state(
    favorites: [EdgeLabel] = [], links: [EdgeLabel] = [], backlinks: [EdgeLabel] = [], tags: [EdgeLabel] = []
) -> NodeState {
    func rows(_ labels: [EdgeLabel]) -> [MockNodeVM.TransitionTemplate] { labels.map { .init(transition: $0) } }
    return MockNodeVM(
        nid: NID(fake: 1), favoriteLinks: rows(favorites), links: rows(links), backlinks: rows(backlinks), tags: tags
    ).state.loaded!
}

/// The rows that are found, by what they show.
@MainActor private func found(_ typed: String, in state: NodeState) -> [String] {
    RowFilter(typed).sections(of: state).flatMap(\.rows).map {
        $0.isTag ? $0.tagNames.map(\.shownAsTag).joined() : $0.transition.shownName
    }
}

@MainActor @Test func rowsAreFoundByWhatTheyShow() {
    let state = state(
        favorites: ["Trip to Kyōto"], links: ["caf\u{e9}", "cafe\u{301} au lait", "travel plans"],
        backlinks: ["used by"], tags: ["travel", "food"])
    // without regard to case, accents, and how an accent is written
    for typed in ["cafe", "CAFÉ", "caf\u{e9}", "cafe\u{301}"] {
        #expect(found(typed, in: state) == ["caf\u{e9}", "cafe\u{301} au lait"])
    }
    #expect(found("kyoto", in: state) == ["Trip to Kyōto"])
    // each word, in any order
    #expect(found("lait caf", in: state) == ["cafe\u{301} au lait"])
    #expect(found("lait used", in: state) == [])
    // a tag is shown with its #
    #expect(found("travel", in: state) == ["travel plans", "#travel"])
    #expect(found("#travel", in: state) == ["#travel"])
    // only the beginning of a tag
    for typed in [" \n", "#", " # "] { #expect(found(typed, in: state).count == state.rows.count) }
    #expect(found("#travel #", in: state) == ["#travel"])
}

@MainActor @Test func sectionsWithoutARowGo() {
    let state = state(favorites: ["b"], links: ["a"], backlinks: ["ab"])
    func titles(_ typed: String) -> [String?] { RowFilter(typed).sections(of: state).map(\.title) }
    #expect(titles("a") == [nil, "Backlinks"])
    #expect(titles("c") == [])
}

@Test func whatTheTagsThatWereReadAreEnoughFor() {
    func narrows(_ typed: String, _ other: String) -> Bool { RowFilter(typed).narrows(RowFilter(other)) }
    #expect(narrows("#tra", "#t") && narrows("travel", "É") && narrows("caf\u{e9}s", "CAFE"))
    #expect(narrows("photo", "photo #japan"))
    #expect(!narrows("photo #japan", "photo") && !narrows("#t", "#tr") && !narrows("travel", "#t"))
    #expect(!narrows("a", "") && !narrows("", "a") && !narrows("", ""))
}

/// A new graph in which `open` has links with the label `photo` to the nodes, which have these tags.
private func graph(
    ofNodeFiles: Bool, open: NID, to nodes: [(NID, tag: String?)], withoutFileOf missing: String? = nil
) async throws -> any GraphRepository {
    let directory = FileManager.default.temporaryDirectory.appending(path: "RowSearchTests-\(UUID().uuidString)")
    let tags = Dictionary(grouping: nodes.filter { $0.tag != nil }, by: { $0.tag! }).mapValues { $0.map(\.0) }
    guard ofNodeFiles else {
        let store = try await LogGraphRepository.createGraph(at: directory, options: .app)
        try await store.edit { graph in
            for (node, tag) in nodes {
                try graph.insertEdge(
                    from: NodeID(open.representation)!, .text("photo"), to: NodeID(node.representation)!)
                if let tag { try graph.addTag(tag, to: NodeID(node.representation)!) }
            }
        }
        return await LogGraphRepository(store: store)
    }
    try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
    let repository = try await FilesystemGraphRepository(
        basePath: directory, filePresenterManager: FilePresenterManager.shared)
    let tagNodes = tags.mapValues { _ in NID.random() }
    var files = [
        Node(id: open, outgoing: ["photo": Set(nodes.map(\.0))], incoming: [:]),
        Node(id: .tags, outgoing: Dictionary(
            uniqueKeysWithValues: tagNodes.map { (EdgeLabel($0), [$1]) }), incoming: [:]),
    ]
    files += nodes.map { node, tag in
        Node(id: node, outgoing: [:], incoming: ["photo": [open]].merging(
            tag.map { ["": [tagNodes[$0]!]] } ?? [:], uniquingKeysWith: { a, _ in a }))
    }
    files += tags.filter { $0.key != missing }.map { tag, members in
        Node(id: tagNodes[tag]!, outgoing: ["": Set(members)], incoming: [EdgeLabel(tag): [.tags]])
    }
    for file in files { try JSONEncoder().encode(file).write(to: directory.appending(metaPathFor: file.id)) }
    return repository
}

private extension RowSearch {
    var found: Set<NID>? { result.map { Set($0.sections.flatMap(\.rows).map(\.destinationNid)) } }
}

/// Follows the rows and the tags as the screen does, but nothing starts again by itself.
@MainActor private func search(
    _ typed: String, _ vm: GraphRepositoryNodeVM, _ body: @MainActor (RowSearch) async throws -> Void
) async throws {
    let search = RowSearch()
    search.patience = .seconds(3600)  // a busy machine reads the tags late
    search.typed = typed
    let tasks = [
        Task { await vm.subscribe() }, Task { await search.followRows(of: vm) },
        Task { await search.readTags(of: vm) },
    ]
    defer { tasks.forEach { $0.cancel() } }
    try await body(search)
}

/// A row knows its tags only once it was on the screen, which none of these was.
@MainActor @Test(.timeLimit(.minutes(2)), arguments: [true, false])
func rowsAreFoundByTagsThatNeverShowed(ofNodeFiles: Bool) async throws {
    let (open, red, blue, plain) = (NID.random(), NID.random(), NID.random(), NID.random())
    let repository = try await graph(
        ofNodeFiles: ofNodeFiles, open: open, to: [(red, "red"), (blue, "blue"), (plain, nil)])
    let vm = GraphRepositoryNodeVM(nid: open, graphRepository: repository)
    try await search("photo #RE", vm) { search in
        try await eventually("the result") { search.found != nil }
        // not first without what the tags find
        #expect(search.found == [red] && search.result?.tagReading == .done)
        #expect(vm.state.loaded?.links.allSatisfy { !$0.tags.isLoaded } == true)

        if repository.isEditable {
            try await repository.addTag("reading", to: plain)
            try await eventually("the new tag") { search.found == [red, plain] }
            try await repository.deleteEdge(from: open, to: red, via: "photo", evenIfLost: true)
            try await eventually("the link to go") { search.found == [plain] }
        }
        search.typed = ""
        try await eventually("no filter") { search.found == nil }
    }
}

/// Rows show a tag whose own file is missing, so that nothing was found would be false.
@MainActor @Test(.timeLimit(.minutes(2))) func aTagThatCannotBeReadIsReported() async throws {
    let (open, red, blue) = (NID.random(), NID.random(), NID.random())
    let repository = try await graph(
        ofNodeFiles: true, open: open, to: [(red, "red"), (blue, "redder")], withoutFileOf: "red")
    try await search("#red", GraphRepositoryNodeVM(nid: open, graphRepository: repository)) { search in
        try await eventually("the result") { search.result?.tagReading == .incomplete }
        #expect(search.found == [blue])
    }
}

/// Neither the links nor the other tags cost anything, and typing on reads nothing again.
@MainActor @Test(.timeLimit(.minutes(2))) func aFilterReadsOnlyTheTagsThatItFinds() async throws {
    let open = NID.random()
    let nodes = (0..<10_000).map { (NID.random(), tag: $0 % 2 == 0 ? "tag-\($0 % 200)-" : nil) }
    let repository = try #require(
        try await graph(ofNodeFiles: false, open: open, to: nodes) as? LogGraphRepository)
    let vm = GraphRepositoryNodeVM(nid: open, graphRepository: repository)
    let subscription = Task { await vm.subscribe() }
    defer { subscription.cancel() }
    try await eventually("the links") { vm.state.loaded?.links.count == 10_000 }
    // the first subscriptions can each read a node, and none of them comes later
    try await Task.sleep(for: .milliseconds(200))

    let before = await repository.readings
    try await search("tag-1", vm) { search in
        // tag-10-, tag-12- to tag-18-, and tag-100- to tag-198-
        try await eventually("the tags") { search.found?.count == 55 * 50 }
        // the node screen has read the node that holds all tags
        let readings = await repository.readings - before
        #expect(readings == 55)

        let tagReadings = search.tagReadings
        search.typed = "#tag-10"
        try await eventually("fewer tags") { search.found?.count == 6 * 50 }
        #expect(search.tagReadings == tagReadings)
        #expect(await repository.readings - before == 55)
    }
}

/// The data of a node is shown instead of its list, but not while someone uses the list's field.
@MainActor @Test(.timeLimit(.minutes(2))) func theListStaysWhenDataArrives() async throws {
    let open = NID.random()
    let repository = try await graph(ofNodeFiles: false, open: open, to: [(.random(), nil), (.random(), nil)])
    let node = GraphRepositoryNodeVM(nid: open, graphRepository: repository)
    let window = try await makeWindow()
    defer { window.isHidden = true }
    window.rootViewController = UIHostingController(
        rootView: NavigationStack { NodeScreen(of: node.eraseToAnyNodeVM()) })
    window.makeKeyAndVisible()
    func field() -> UISearchTextField? {
        func all(_ view: UIView) -> [UIView] { [view] + view.subviews.flatMap(all) }
        return all(window).lazy.compactMap { $0 as? UISearchTextField }.first
    }
    try await eventually("the field") { field() != nil }
    let typing = try #require(field())
    try await eventually("the keyboard") { typing.becomeFirstResponder() }
    typing.insertText("photo")
    try await Task.sleep(for: .seconds(1))
    let state = try #require(node.state.loaded)
    node.state = .loaded(NodeState(
        data: .loaded(DataWithURL(data: LocalData(Data("hello".utf8)), url: URL(filePath: "/x"))),
        favoriteLinks: nil, links: state.links, worseLinks: nil, backlinks: [], tags: []))
    // longer than it takes to show
    try await Task.sleep(for: .seconds(1))
    #expect(field() === typing && typing.isFirstResponder && typing.text == "photo")
}
