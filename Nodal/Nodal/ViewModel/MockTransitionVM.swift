//
//  MockTransitionVM.swift
//  Nodal
//
//  Created by Devin Lehmacher on 6/22/24.
//

import Foundation

@Observable
class MockTransitionVM: TransitionVM {
    let destinationNid: NID
    var transition: EdgeLabel
    let tagNames: [EdgeLabel]
    let direction: Direction
    let thumbnail: Loading<ThumbnailValue>
    let timestamp: Loading<Date?>
    let tags: Loading<[EdgeLabel]>
    let facts: NodeFacts? = nil
    var isFavorite: Bool
    var isWorse: Bool
    let destination: AnyNodeVM
    let hasData = false

    init(
        transition: EdgeLabel = "",
        section: NodeSection = .other,
        thumbnail: Loading<ThumbnailValue> = .loaded(.noThumbnail),
        timestamp: Loading<Date?> = .loaded(nil),
        tags: Loading<[EdgeLabel]> = .loaded([]),
        destination: AnyNodeVM? = nil
    ) {
        self.destinationNid = Self.nextNid()
        self.transition = transition
        self.thumbnail = thumbnail
        self.timestamp = timestamp
        self.tags = tags
        self.tagNames = section.tagNames
        self.direction = section.direction
        self.isFavorite = section == .favorites
        self.isWorse = section == .worse
        self.destination = destination ?? MockNodeVM(nid: destinationNid).eraseToAnyNodeVM()
    }

    func subscribe() async {}
    func toggleFavorite() async throws {}
    func toggleWorse() async throws {}
    func addTag(_ tag: String) async throws {}
    func fetchThumbnail() {}
    func dataFile() async throws -> URL { URL(filePath: destinationNid.dataPath) }
    func updateTransitionName(to newName: String) {}
    let canRemoveLinks = true
    func removeLink(evenIfLost: Bool) async throws {}
    func removeTag(_ tag: EdgeLabel, evenIfLost: Bool) async throws {}

    private static var lastUsedNid = 0
    static func nextNid() -> NID {
        lastUsedNid += 1
        return NID(fake: lastUsedNid)
    }
}
