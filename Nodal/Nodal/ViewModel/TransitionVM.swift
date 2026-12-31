//
//  LinkForTransitionVM.swift
//  Nodal
//
//  Created by Devin Lehmacher on 3/26/23.
//

import Foundation
import SwiftUI

enum Direction {
    case forward
    case backward
}

enum ThumbnailValue: Equatable {
    static func == (lhs: ThumbnailValue, rhs: ThumbnailValue) -> Bool {
        switch (lhs, rhs) {
        case (.noThumbnail, .noThumbnail):
            true
        case (.cloudFile, .cloudFile):
            true
        case (.largeCloudFile(let lhs), .largeCloudFile(let rhs)):
            lhs == rhs
        case (.thumbnail(let lhs), .thumbnail(let rhs)):
            Loading.equalityCheck(
                loadedCheck: { $0.isEqual($1) },
                errorCheck: { "\($0)" == "\($1)" }
            )(lhs, rhs)
        default: false
        }
    }
    
    case noThumbnail

    /// File isn't on device so we won't attempt to generate a thumbnail
    case cloudFile

    /// Too large to be downloaded for a thumbnail: the node itself offers that.
    case largeCloudFile(size: UInt64)

    case thumbnail(Loading<UIImage>)
}

@MainActor
protocol TransitionVM: AnyObject, Observable, Identifiable {
    var direction: Direction { get }

    var destinationNid: NID { get }

    var transition: EdgeLabel { get set }

    /// Of the destination, if this is a tag of the open node, and none for any other link.
    var tagNames: [EdgeLabel] { get }

    var thumbnail: Loading<ThumbnailValue> { get }

    /// How many rows are above this one, whose thumbnails are made first.
    var place: Int { get set }

    var timestamp: Loading<Date?> { get }

    var tags: Loading<[EdgeLabel]> { get }

    /// What the graph says of the destination, once its tags are loaded.
    var linkedNode: LinkedNode? { get }

    var isFavorite: Bool { get set }

    var isWorse: Bool { get set }

    var destination: AnyNodeVM { get }

    /// Whether the destination has data, as far as is known.
    var hasData: Bool { get }

    /// A file with the destination's data for other programs (``GraphRepository/dataFile(of:)``).
    func dataFile() async throws -> URL

    func subscribe() async

    /// Puts a child in the source's favorites, or takes it out. Throws if the graph refused it or
    /// it failed.
    func toggleFavorite() async throws

    /// Puts a child in the source's worse links, or takes it out.
    func toggleWorse() async throws

    /// Tags the destination, as the CLI's `tag #tag node` does.
    func addTag(_ tag: String) async throws

    func fetchThumbnail()

    /// See ``GraphRepository/canRemoveLinks``.
    var canRemoveLinks: Bool { get }

    /// See ``GraphRepository/deleteEdge(from:to:via:evenIfLost:)``.
    func removeLink(evenIfLost: Bool) async throws

    /// Takes one of the destination's tags away.
    func removeTag(_ tag: EdgeLabel, evenIfLost: Bool) async throws
}

extension TransitionVM {
    var isTag: Bool { !tagNames.isEmpty }

    /// For the button that removes the link, which shows only "Remove" to those who see its row.
    var removalDescription: String {
        isTag ? "Remove tag \(tagNames.map(\.shownName).joined(separator: ", "))" : "Remove link"
    }

    /// Whether the first button at the trailing edge of the row changes a list, so that swiping all the
    /// way may press it. Otherwise the only one removes the link, and must be tapped.
    var allowsFullTrailingSwipe: Bool { direction == .forward && (isWorse || !isFavorite) }
}
