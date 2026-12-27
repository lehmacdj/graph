//
//  MockNodeVM.swift
//  Nodal
//
//  Created by Devin Lehmacher on 6/22/24.
//

import Foundation

class MockNodeVM: NodeVM {
    let nid: NID
    var state: Loading<NodeState>

    init(nid: NID, state: Loading<NodeState> = .loading) {
        self.nid = nid
        self.state = state
    }

    convenience init(
        nid: NID,
        data: Data? = nil,
        favoriteLinks: [TransitionTemplate]? = nil,
        links: [TransitionTemplate] = [],
        worseLinks: [TransitionTemplate]? = nil,
        backlinks: [TransitionTemplate] = [],
        tags: [EdgeLabel] = []
    ) {
        self.init(
            nid: nid,
            state: .loaded(
                NodeState(
                    data: data.map { .loaded(DataWithURL(data: LocalData($0), url: URL(filePath: nid.dataPath))) } ?? .noData,
                    favoriteLinks: favoriteLinks.map { $0.map(\.asFavorites) },
                    links: links.map(\.asOther),
                    worseLinks: worseLinks.map { $0.map(\.asWorse) },
                    backlinks: backlinks.map(\.asBacklink),
                    tags: tags
                )
            )
        )
    }

    var sortOrder: NodeSortOrder = .transitionThenTimestamp(timestampOrder: .newerFirst)

    func subscribe() async {}
    func reload() async {}
    func addTag(_ tag: String) async throws {}
    let canRemoveLinks = true
    func removeTag(_ tag: EdgeLabel, evenIfLost: Bool) async throws {}
    func retryData(at url: URL) async {}
    func dataFile() async throws -> URL { URL(filePath: nid.dataPath) }
    func dataDescription() async -> DataDescription? { nil }
    func keep(_ version: DataConflict.Version, in conflict: DataConflict) async throws {}
    func keepAll(in conflict: DataConflict) async throws {}
    func dataUpdates(
        of version: DataConflict.Version, downloading: Bool
    ) async -> AsyncStream<Loading<LocalData>> { .noVersions }
    func forceRemove() async throws {}
}

extension MockNodeVM {
    struct TransitionTemplate {
        let transition: EdgeLabel
        let thumbnail: Loading<ThumbnailValue>
        let timestamp: Loading<Date?>
        let destination: AnyNodeVM?

        init(
            transition: EdgeLabel = "",
            thumbnail: Loading<ThumbnailValue> = .loaded(.noThumbnail),
            timestamp: Loading<Date?> = .loaded(nil),
            destination: AnyNodeVM? = nil
        ) {
            self.transition = transition
            self.thumbnail = thumbnail
            self.timestamp = timestamp
            self.destination = destination
        }

        @MainActor
        func intoVM(section: NodeSection) -> AnyTransitionVM {
            MockTransitionVM(
                transition: transition,
                section: section,
                thumbnail: thumbnail,
                timestamp: timestamp,
                destination: destination
            )
            .eraseToAnyTransitionVM()
        }

        @MainActor
        var asFavorites: AnyTransitionVM {
            intoVM(section: .favorites)
        }

        @MainActor
        var asOther: AnyTransitionVM {
            intoVM(section: .other)
        }

        @MainActor
        var asWorse: AnyTransitionVM {
            intoVM(section: .worse)
        }

        @MainActor
        var asBacklink: AnyTransitionVM {
            intoVM(section: .backlink)
        }
    }
}
