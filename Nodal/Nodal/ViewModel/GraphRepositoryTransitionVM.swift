//
//  GraphRepositoryTransitionVM.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/15/24.
//

import Foundation
import UIKit

@Observable
final class GraphRepositoryTransitionVM: TransitionVM {
    private let graphRepository: GraphRepository

    init(
        graphRepository: GraphRepository,
        sourceNid: NID,
        transition: NodeTransition,
        timestamp: Loading<Date?>,
        configuredForSection section: NodeSection
    ) {
        self.graphRepository = graphRepository
        self.sourceNid = sourceNid
        self.destinationNid = transition.nid
        self.transition = transition.transition
        self.timestamp = timestamp
        self.tagNames = section.tagNames
        self.direction = section.direction
        self.isFavorite = section == .favorites
        self.isWorse = section == .worse
    }

    let sourceNid: NID
    let destinationNid: NID
    var direction: Direction
    var transition: EdgeLabel
    var tagNames: [EdgeLabel]
    var isFavorite: Bool
    var isWorse: Bool

    var destination: AnyNodeVM {
        GraphRepositoryNodeVM(nid: destinationNid, graphRepository: graphRepository)
            .eraseToAnyNodeVM()
    }

    var description: String {
        let d = direction == .forward ? ">" : "<"
        return "TransitionVM(\(sourceNid)\(d)\(transition)\(d)\(destinationNid))"
    }

    func subscribe() async {
        await withTaskGroup(of: Void.self) { group in
            withPushLogContext(description + ".subscribeThumbnail") {
                group.addTask { await self.subscribeThumbnail() }
            }
            withPushLogContext(description + ".subscribeTags") {
                group.addTask { await self.subscribeTags() }
            }
        }
    }

    var thumbnail: Loading<ThumbnailValue> = .loaded(.noThumbnail)

    @ObservationIgnored var place = 0

    /// Whether we require the thumbnail to be available locally
    /// Once set to true this should remain true
    private var requireThumbnail = false

    /// Task that tries to fetch the thumbnail
    /// ``runThumbnailSubscription()`` continuously restarts this task so that we can cancel
    /// from ``fetchThumbnail()`` to respect the ``requireThumbnail`` property
    private var updateThumbnailTask: Task<Void, Never>?

    /// The in-flight ``subscribeThumbnail()`` call, if there is one.
    ///
    /// SwiftUI cancels a row's `.task` and starts its replacement immediately, so a new
    /// subscription regularly begins while the previous one is still tearing down. Waiting
    /// for the previous one to finish (instead of returning) is what keeps the cell
    /// subscribed: a dropped subscription leaves it with a stale thumbnail and no update
    /// loop for ``fetchThumbnail()`` to restart, so tapping it does nothing at all until
    /// scrolling recreates the row.
    private var thumbnailSubscription: Task<Void, Never>?

    private func subscribeThumbnail() async {
        while let previous = thumbnailSubscription {
            // `previous` clears the slot from its own `defer`, so it is nil by the time we
            // are resumed unless another subscription got there first
            await previous.value
            if Task.isCancelled { return }
        }
        let subscription = Task { await runThumbnailSubscription() }
        thumbnailSubscription = subscription
        await withTaskCancellationHandler {
            await subscription.value
        } onCancel: {
            subscription.cancel()
        }
    }

    private func runThumbnailSubscription() async {
        logDebug("beginning subscription")
        UnseenThumbnails.shared.remove(self)
        defer {
            logDebug("ending subscription")
            thumbnailSubscription = nil
            if thumbnailImage != nil { UnseenThumbnails.shared.add(self) }
        }
        while !Task.isCancelled {
            // this is trying to:
            // 1. continuously (re-)start the task if it gets cancelled but the parent task (called from SwiftUI isn't)
            // 2. respond to cancellation by stopping any processes that are continuously trying to update the VM
            let task = Task { await updateThumbnailLoop() }
            updateThumbnailTask = task
            await withTaskCancellationHandler {
                await task.value
            } onCancel: {
                task.cancel()
            }
            if !task.isCancelled {
                // if task wasn't cancelled return indicates thumbnail loop finished finished
                return
            }
        }
    }

    /// The data that the thumbnail was made of, so that an update without new data doesn't read it again.
    private var thumbnailData: LocalData?
    /// Nil if the data isn't an image.
    private var thumbnailImage: ShownData?

    /// The next subscription makes the thumbnail again. Until then its place is as high as with it.
    fileprivate func dropThumbnail() {
        (thumbnailData, thumbnailImage) = (nil, nil)
        if case .loaded(.thumbnail(.loaded)) = thumbnail { thumbnail = .loaded(.thumbnail(.loading)) }
    }

    private func updateThumbnailLoop() async {
        defer {
            updateThumbnailTask = nil
            switch thumbnail {
            case .loading: thumbnail = .idle
            default: break
            }
        }
        switch thumbnail {
        case .idle: thumbnail = .loading
        case .failed: return
        case .loaded, .loading: break
        }

        do {
            let updatesSequence = await graphRepository.dataUpdates(
                for: destinationNid, requireThumbnail ? .needDataEvenIfRemote : .wantDataIfLocal)
            var last: UntypedDataValue?
            // in a graph of node files an update can be news of the node only, and making an image takes long
            for try await update in updatesSequence where update != last {
                last = update
                switch update {
                case .dataNotChecked:
                    fatalError("we always request at least .wantDataIfLocal")
                case .data(.loaded(let dataWithURL)), .dataIfLocal(.localData(let dataWithURL)):
                    hasData = true
                    if thumbnailData != dataWithURL.data {
                        let image = try await DataReader.thumbnails.image(
                            dataWithURL.data, pixels: ShownData.Detail.preview.pixels, place: place)
                        try Task.checkCancellation()
                        (thumbnailData, thumbnailImage) = (dataWithURL.data, image)
                    }
                    if case .image(let image, _) = thumbnailImage {
                        thumbnail = .loaded(.thumbnail(.loaded(image)))
                    } else {
                        thumbnail = .loaded(.noThumbnail)
                    }
                case .data(.noData), .dataIfLocal(.noData):
                    thumbnail = .loaded(.noThumbnail)
                    hasData = false
                case .data(.pending):
                    thumbnail = .loaded(.thumbnail(.loading))
                    hasData = true
                case .data(.offered(_, let size)):
                    thumbnail = .loaded(.largeCloudFile(size: size))
                    hasData = true
                case .data(.unavailable(_, let problem)), .dataIfLocal(.unavailable(_, let problem)):
                    thumbnail = .loaded(.thumbnail(.failed(problem)))
                    hasData = true
                case .dataIfLocal(.remoteDataExists):
                    thumbnail = .loaded(.cloudFile)
                    hasData = true
                }
            }
            logDebug("exited update loop (Task.isCancelled=\(Task.isCancelled))")
        } catch is CancellationError {
            // nobody sees the row any more
        } catch {
            logError(error)
            (thumbnailData, thumbnailImage) = (nil, nil)
            thumbnail = .failed(error)
        }
    }

    var timestamp: Loading<Date?>

    var tags: Loading<[EdgeLabel]> = .idle

    var linkedNode: LinkedNode?

    var hasData = false

    func dataFile() async throws -> URL {
        try await graphRepository.dataFile(of: destinationNid)
    }

    private var isSubscribedToTags = false

    private func subscribeTags() async {
        defer {
            isSubscribedToTags = false
            switch tags {
            case .loading: tags = .idle
            default: break
            }
        }
        switch tags {
        case .idle: tags = .loading
        case .failed: return
        case .loaded, .loading: break
        }

        do {
            for try await node in await graphRepository.linkedNodeUpdates(for: destinationNid) {
                tags = .loaded(node.tags.sorted())
                linkedNode = node
            }
        } catch {
            logError(error)
            tags = .failed(error)
        }
    }

    func fetchThumbnail() {
        withPushLogContext(description + ".fetchThumbnail", operation: _fetchThumbnail)
    }

    func _fetchThumbnail() {
        guard case .loaded(.cloudFile) = thumbnail else {
            logWarn("can't fetch thumbnail unless it is available remotely")
            return
        }
        // Show the spinner before doing anything else. The update loop may not be running
        // yet, and a download requested by an earlier tap can still be in flight, so
        // leaving the cell showing the cloud icon makes the tap look ignored until the
        // download happens to complete.
        thumbnail = .loaded(.thumbnail(.loading))
        guard !requireThumbnail else {
            logInfo("thumbnail fetch was already requested; waiting for it")
            return
        }
        requireThumbnail = true
        if let updateThumbnailTask {
            // cancelling makes the subscription restart the loop, which then requests the
            // data with .needDataEvenIfRemote
            updateThumbnailTask.cancel()
        } else {
            // requireThumbnail is sticky, so the next update loop still downloads the data
            logWarn("no update thumbnail task to cancel")
        }
    }

    func toggleFavorite() async throws {
        assert(direction == .forward, "only children are in a node's favorites")
        try await graphRepository.set(
            destinationNid, of: sourceNid, in: .favorites, included: !isFavorite
        )
    }

    func toggleWorse() async throws {
        assert(direction == .forward, "only children are in a node's worse links")
        try await graphRepository.set(
            destinationNid, of: sourceNid, in: .worse, included: !isWorse
        )
    }

    func addTag(_ tag: String) async throws {
        try await graphRepository.addTag(tag, to: destinationNid)
    }

    var isEditable: Bool { graphRepository.isEditable }

    func removeLink(evenIfLost: Bool) async throws {
        let (from, to) = direction == .forward ? (sourceNid, destinationNid) : (destinationNid, sourceNid)
        try await graphRepository.deleteEdge(from: from, to: to, via: transition, evenIfLost: evenIfLost)
    }

    func removeTag(_ tag: EdgeLabel, evenIfLost: Bool) async throws {
        try await graphRepository.removeTag(tag, from: destinationNid, evenIfLost: evenIfLost)
    }

    // MARK: special interop for GraphRepositoryNodeVM

    func configureForSection(_ section: NodeSection) {
        isFavorite = section == .favorites
        isWorse = section == .worse
        direction = section.direction
        tagNames = section.tagNames
    }
}

/// The rows with a thumbnail that nobody sees, of all nodes that are open. Those seen last keep it, so
/// that scrolling back a little shows it at once. Each takes about 2 MB, so thousands would use up the
/// memory of the device.
@MainActor
final class UnseenThumbnails {
    static let shared = UnseenThumbnails()
    static let limit = 60

    private struct Row { weak var vm: GraphRepositoryTransitionVM? }
    private var rows: [Row] = []

    fileprivate func add(_ vm: GraphRepositoryTransitionVM) {
        remove(vm)
        rows.append(Row(vm: vm))
        if rows.count > Self.limit { rows.removeFirst().vm?.dropThumbnail() }
    }

    fileprivate func remove(_ vm: GraphRepositoryTransitionVM) {
        rows.removeAll { $0.vm == nil || $0.vm === vm }
    }
}
