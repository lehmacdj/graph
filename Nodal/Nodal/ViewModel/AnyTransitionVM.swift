//
//  AnyTransitionVM.swift
//  Nodal
//
//  Created by Devin Lehmacher on 7/30/23.
//

import Combine
import Foundation

@Observable final class AnyTransitionVM: TransitionVM {
    init(erasing underlying: any TransitionVM) {
        self.id = ObjectIdentifier(underlying)
        self.underlying = underlying
    }

    private var underlying: any TransitionVM

    /// Identity has to come from the wrapped view model, not from `self`.
    ///
    /// `GraphRepositoryNodeVM` re-erases its (reused) transition view models on
    /// every graph update, so the default `ObjectIdentifier(self)` identity
    /// would change every update and make `ForEach` tear down and rebuild every
    /// row of the list.
    nonisolated let id: ObjectIdentifier

    var direction: Direction { underlying.direction }

    var destinationNid: NID { underlying.destinationNid }

    var destination: AnyNodeVM {
        underlying.destination
    }

    var transition: EdgeLabel {
        get { underlying.transition }
        set { underlying.transition = newValue }
    }

    var tagNames: [EdgeLabel] { underlying.tagNames }

    var thumbnail: Loading<ThumbnailValue> {
        get { underlying.thumbnail }
    }

    var place: Int {
        get { underlying.place }
        set { underlying.place = newValue }
    }

    var timestamp: Loading<Date?> {
        get { underlying.timestamp }
    }

    var tags: Loading<[EdgeLabel]> {
        get { underlying.tags }
    }

    var linkedNode: LinkedNode? { underlying.linkedNode }

    var isFavorite: Bool {
        get { underlying.isFavorite }
        set { underlying.isFavorite = newValue }
    }

    var isWorse: Bool {
        get { underlying.isWorse }
        set { underlying.isWorse = newValue }
    }

    var hasData: Bool { underlying.hasData }

    func dataFile() async throws -> URL {
        try await underlying.dataFile()
    }

    func subscribe() async {
        await underlying.subscribe()
    }

    func toggleFavorite() async throws {
        try await underlying.toggleFavorite()
    }

    func toggleWorse() async throws {
        try await underlying.toggleWorse()
    }

    func addTag(_ tag: String) async throws {
        try await underlying.addTag(tag)
    }

    func fetchThumbnail() {
        underlying.fetchThumbnail()
    }

    var canRemoveLinks: Bool { underlying.canRemoveLinks }

    func removeLink(evenIfLost: Bool) async throws {
        try await underlying.removeLink(evenIfLost: evenIfLost)
    }

    func removeTag(_ tag: EdgeLabel, evenIfLost: Bool) async throws {
        try await underlying.removeTag(tag, evenIfLost: evenIfLost)
    }
}

extension TransitionVM {
    func eraseToAnyTransitionVM() -> AnyTransitionVM {
        AnyTransitionVM(erasing: self)
    }
}
