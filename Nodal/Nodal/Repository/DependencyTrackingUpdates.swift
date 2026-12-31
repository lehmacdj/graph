//
//  DependencyTrackingUpdates.swift
//  Nodal
//
//  Created by Devin Lehmacher on 11/4/24.
//

import Combine
import Foundation

/// One node's stream of values from a ``NodeUpdatesSource``.
struct NodeUpdates<Element> {
    /// Whatever must stay alive while `values` is iterated (for example a cache handle); released
    /// when the subscription ends.
    let keepAlive: (any Sendable)?

    /// The current value, if it is known, followed by every change.
    let values: any AsyncSequence<Element, any Error>
}

/// The per-node streams that ``DependencyTrackingUpdates`` builds `updates(computeValue:)` from.
/// This is all a storage backend has to provide; the dependency tracking is shared.
protocol NodeUpdatesSource: Actor {
    func metadataUpdates(for nid: NID) async throws -> sending NodeUpdates<Node<NoAugmentation>>

    func dataAvailabilityUpdates(for nid: NID) async throws -> sending NodeUpdates<DataAvailability>

    /// Subscribed only while the data is needed: when it is available locally and wanted, or when
    /// it is only available remotely and needed anyway (subscribing is what asks for a download).
    /// Each update names the URL of the data it is about, which is the URL of the node's data
    /// availability while it is current.
    func dataUpdates(for nid: NID) async throws -> sending NodeUpdates<DataUpdate>
}

/// Erases a sequence's failure type to `any Error`, for ``NodeUpdates/values``.
func eraseFailure<S: AsyncSequence>(_ sequence: S) -> any AsyncSequence<S.Element, any Error> {
    sequence.mapFailure { $0 as any Error }
}

/// The `AsyncSequence` returned by ``GraphRepository/updates(computeValue:)``: just a factory for
/// ``DependencyTrackingIterator``, which does all of the heavy lifting.
struct DependencyTrackingUpdates<T: Sendable>: AsyncSequence, Sendable {
    let source: any NodeUpdatesSource

    let computeValue: ComputeValueClosure<T>

    init(source: any NodeUpdatesSource, computeValue: @escaping ComputeValueClosure<T>) {
        self.source = source
        self.computeValue = computeValue
    }

    func makeAsyncIterator() -> DependencyTrackingIterator<T> {
        DependencyTrackingIterator<T>(source: source, computeValue: computeValue)
    }
}

actor DependencyTrackingIterator<T: Sendable>: AsyncIteratorProtocol {
    typealias Element = T

    let source: any NodeUpdatesSource
    let computeValue: ComputeValueClosure<T>

    init(
        source: any NodeUpdatesSource,
        computeValue: @escaping ComputeValueClosure<T>
    ) {
        self.source = source
        self.computeValue = computeValue
        self.dependencyEntries = [:]
    }

    func next() async throws -> T? {
        while true {
            while !dependencyEntriesAllComplete || !hasDependencyChangedSinceLastNextResult {
                do {
                    try await waitUntilSomethingChanges()
                } catch {
                    // task was cancelled
                    return nil
                }
            }

            // waitUntilSomethingChanges only works because all of this executes without any suspend points
            if let value = try computeNextValue() {
                hasDependencyChangedSinceLastNextResult = false
                return value
            } else {
                continue
            }
        }
    }

    private struct DM: DependencyManager {
        let untypedGet: (NID, DataNeed) throws(FetchDependencyError) -> Node<UntypedDataValue>

        func fetch<D>(nid: NID, dataNeed: D) throws(FetchDependencyError) -> Node<D.Value> where D : TypedDataNeed {
            let nodeValue = try untypedGet(nid, dataNeed.untyped)
            guard let typedAugmentation = dataNeed.coerceValue(nodeValue.data) else {
                fatalError("type mismatch: wrong augmentation type for data need \(dataNeed.untyped)")
            }
            return nodeValue.withAugmentation(typedAugmentation)
        }

        func fetch(nid: NID, untypedDataNeed: DataNeed) throws(FetchDependencyError) -> Node<UntypedDataValue> {
            try untypedGet(nid, untypedDataNeed)
        }
    }

    private func computeNextValue() throws(DependencyUnavailable) -> T? {
        do {
            let value = try computeValue(DM(untypedGet: trackedGetDependency(_:dataNeed:)))
            commitLargestNewRequests()
            return value
        } catch FetchDependencyError.unavailable(let nid) {
            // nothing will change it: waiting would never end
            throw DependencyUnavailable(nid: nid, underlying: dependencyEntries[nid]?.failure)
        } catch FetchDependencyError.cacheMiss {
            clearLargestNewRequests()
            return nil
        } catch FetchDependencyError.missingDependencies {
            clearLargestNewRequests()
            return nil
        } catch {
            logWarn("non-standard error thrown from computeValue: \(error)")
            clearLargestNewRequests()
            return nil
        }
    }

    // MARK: dependency management

    // theoretically I would like this to be ~Copyable because it manages some subscriptions that could cause memory leaks if doubled
    // Currently however the Swift standard library barely supports ~Copyable so using it is too painful to be worth doing
    private struct DependencyEntry {
        let nid: NID
        let source: any NodeUpdatesSource
        weak var iterator: DependencyTrackingIterator<T>?

        init(nid: NID, dataNeed: DataNeed, source: any NodeUpdatesSource, iterator: DependencyTrackingIterator<T>) {
            self.nid = nid
            self.dataNeed = dataNeed
            self.source = source
            self.iterator = iterator
            // this needs to be set for the first run where we don't call completeValue too
            self.largestNewDataNeed.insert(dataNeed)
            self.metadataSubscription = Self.setupMetadataSubscription(nid: nid, source: source, iterator: iterator)
        }

        /// Requested data need for this node
        var dataNeed: DataNeed

        /// As we run computeValue we track the data need requested on its reruns
        /// We use this to compute the maximum data need requested on the previous run which becomes the new data need
        var largestNewDataNeed = Max<DataNeed>()

        /// AnyCancellable that cancels a task that updates mostRecentValue when metadataHandle emits updates for the node
        var metadataSubscription: AnyCancellable

        /// Cached value from the most recent update we received from the source.
        var mostRecentValue: Node<NoAugmentation>?

        /// Why the subscription to the node's metadata, or to its data availability, ended before it
        /// gave a value (its node file is missing, say). The entry then counts as complete, so that a
        /// value that can do without the node is computed instead of waiting for it forever.
        var failure: (any Error)?

        var dataAvailabilitySubscription: AnyCancellable?

        /// Cached value from the most recent update we received from the source.
        var mostRecentDataAvailability: DataAvailability?

        var dataSubscription: AnyCancellable?

        /// Cached value from the most recent update we received from the source. Only used while
        /// its URL is that of ``mostRecentDataAvailability``: an update about earlier data (which
        /// the source replays to a new subscription, say) is never combined with newer data.
        var mostRecentData: DataUpdate?

        var effectiveDataNeed: DataNeed {
            max(dataNeed, largestNewDataNeed.max ?? dataNeed)
        }

        var isDataNeeded: Bool {
            switch mostRecentDataAvailability {
            case .availableLocally where effectiveDataNeed >= .wantDataIfLocal:
                fallthrough
            case .availableRemotely where effectiveDataNeed >= .needDataEvenIfRemote:
                return true
            case nil, .noData, .availableLocally, .availableRemotely:
                return false
            }
        }

        static func setupMetadataSubscription(
            nid: NID,
            source: any NodeUpdatesSource,
            iterator: DependencyTrackingIterator
        ) -> AnyCancellable {
            let task = Task { [nid, source, weak iterator] in
                do {
                    let updates = try await source.metadataUpdates(for: nid)
                    for try await nodeValue in updates.values {
                        await iterator?.updateEntry(for: nid) { entry in
                            guard entry.mostRecentValue != nodeValue else { return false }
                            entry.mostRecentValue = nodeValue
                            return true
                        }
                    }
                    _ = updates.keepAlive // needs to live until here so that updates doesn't get deallocated
                    logVerbose("metadata subscription for \(nid) finishing")
                    if !Task.isCancelled {
                        await iterator?.recordFailure(for: nid, UpdatesEnded(), without: \.mostRecentValue)
                    }
                } catch {
                    logError(error)
                    if !Task.isCancelled {
                        await iterator?.recordFailure(for: nid, error, without: \.mostRecentValue)
                    }
                }
            }
            return AnyCancellable { task.cancel() }
        }

        mutating func setupDataSubscriptions() {
            guard effectiveDataNeed > .dataNotNeeded else {
                dataAvailabilitySubscription = nil
                dataSubscription = nil
                mostRecentData = nil
                return
            }

            if dataAvailabilitySubscription == nil {
                let dataAvailabilityTask = Task { [nid, source, weak iterator] in
                    do {
                        let updates = try await source.dataAvailabilityUpdates(for: nid)
                        for try await dataAvailability in updates.values {
                            await iterator?.updateEntry(for: nid) { entry in
                                guard entry.mostRecentDataAvailability != dataAvailability else { return false }
                                entry.mostRecentDataAvailability = dataAvailability
                                entry.setupDataSubscriptions()
                                return true
                            }
                        }
                        _ = updates.keepAlive // needs to live until here so that updates doesn't get deallocated
                        logVerbose("data availability subscription for \(nid) finishing")
                    } catch {
                        logError(error)
                        if !Task.isCancelled {
                            await iterator?.recordFailure(for: nid, error, without: \.mostRecentDataAvailability)
                        }
                    }
                }
                dataAvailabilitySubscription = AnyCancellable { dataAvailabilityTask.cancel() }
            }

            guard isDataNeeded else {
                dataSubscription = nil
                // data read for an earlier availability (before the data was removed, say) must
                // not be combined with the new one
                mostRecentData = nil
                return
            }

            if dataSubscription == nil {
                let dataTask = Task { [nid, source, weak iterator] in
                    do {
                        let updates = try await source.dataUpdates(for: nid)
                        for try await data in updates.values {
                            await iterator?.updateEntry(for: nid) { entry in
                                guard entry.mostRecentData != data else { return false }
                                entry.mostRecentData = data
                                return true
                            }
                        }
                        _ = updates.keepAlive // needs to live until here so that updates doesn't get deallocated
                        logVerbose("data subscription for \(nid) finishing")
                    } catch {
                        logError(error)
                    }
                }
                dataSubscription = AnyCancellable { dataTask.cancel() }
            }
        }

        enum IncompleteValueReason: Error {
            case missingMetadata
            case unavailable
            case needDataAvailability
            case needData
        }

        /// The data update about the data at `url`, if there is one.
        private func update(for url: URL) -> DataUpdate? {
            mostRecentData.flatMap { $0.url == url ? $0 : nil }
        }

        private func _completeValue(withDataNeed dataNeed: DataNeed) throws -> Node<UntypedDataValue> {
            guard let mostRecentValue else {
                throw failure == nil ? IncompleteValueReason.missingMetadata : .unavailable
            }

            switch (dataNeed, mostRecentDataAvailability) {
            case (.dataNotNeeded, _):
                return mostRecentValue.withAugmentation(.dataNotChecked)
            case (_, .none):
                throw failure == nil ? IncompleteValueReason.needDataAvailability : .unavailable
            case (.wantDataIfLocal, .noData):
                return mostRecentValue.withAugmentation(.dataIfLocal(.noData))
            case (.wantDataIfLocal, .availableLocally(let url)):
                switch update(for: url) {
                case .content(let data, _):
                    return mostRecentValue.withAugmentation(
                        .dataIfLocal(.localData(DataWithURL(data: data, url: url))))
                case .unavailable(_, let problem):
                    return mostRecentValue.withAugmentation(.dataIfLocal(.unavailable(url, problem)))
                case .pending, .offered, nil:
                    // reading local data is quick
                    throw IncompleteValueReason.needData
                }
            case (.wantDataIfLocal, .availableRemotely(let url)):
                return mostRecentValue.withAugmentation(.dataIfLocal(.remoteDataExists(url)))
            case (.needDataEvenIfRemote, .noData):
                return mostRecentValue.withAugmentation(.data(.noData))
            case (.needDataEvenIfRemote, .availableLocally(let url)):
                switch update(for: url) {
                case .content(let data, _):
                    return mostRecentValue.withAugmentation(.data(.loaded(DataWithURL(data: data, url: url))))
                case .unavailable(_, let problem):
                    return mostRecentValue.withAugmentation(.data(.unavailable(url, problem)))
                case .pending:
                    return mostRecentValue.withAugmentation(.data(.pending(url)))
                case .offered(_, let size):
                    return mostRecentValue.withAugmentation(.data(.offered(url, size: size)))
                case nil:
                    // reading local data is quick
                    throw IncompleteValueReason.needData
                }
            case (.needDataEvenIfRemote, .availableRemotely(let url)):
                switch update(for: url) {
                case .content(let data, _):
                    // the availability may lag behind a download that just finished
                    return mostRecentValue.withAugmentation(.data(.loaded(DataWithURL(data: data, url: url))))
                case .unavailable(_, let problem):
                    return mostRecentValue.withAugmentation(.data(.unavailable(url, problem)))
                case .offered(_, let size):
                    return mostRecentValue.withAugmentation(.data(.offered(url, size: size)))
                case .pending, nil:
                    // complete, so that what depends on more than the data can be shown meanwhile
                    return mostRecentValue.withAugmentation(.data(.pending(url)))
                }
            }
        }

        var isValueComplete: Bool {
            do {
                _ = try _completeValue(withDataNeed: dataNeed)
                return true
            } catch IncompleteValueReason.unavailable {
                return true
            } catch {
                return false
            }
        }

        mutating func completeValue(withDataNeed dataNeed: DataNeed) throws -> Node<UntypedDataValue> {
            largestNewDataNeed.insert(dataNeed)
            setupDataSubscriptions()
            return try _completeValue(withDataNeed: dataNeed)
        }

        consuming func resetDataNeedRequest(merge: (_ old: DataNeed, _ newMax: DataNeed) -> DataNeed) -> Self {
            guard let newDataNeed = largestNewDataNeed.max else {
                return self
            }
            self.dataNeed = merge(self.dataNeed, newDataNeed)
            self.largestNewDataNeed.reset()
            setupDataSubscriptions()
            return self
        }
    }

    /// Cleans up dependency entries after an unsuccessful run
    /// Pessimistically assumes that we may need the maximum requested by any previous failed run.
    private func clearLargestNewRequests() {
        dependencyEntries = dependencyEntries
            .mapValues { entry in entry.resetDataNeedRequest(merge: max) }
    }

    /// Cleans up dependency entries to update dependency tracking based on the latest call that we made
    /// This should be called whenever we successfully compute a value to commit the computed dependencies as a final set.
    private func commitLargestNewRequests() {
        dependencyEntries = dependencyEntries
            .filter { (_, entry) in
                // if we didn't get a new request we no longer have a dependency on a given node
                entry.largestNewDataNeed.max != nil
            }
            .mapValues { entry in entry.resetDataNeedRequest(merge: { $1 }) }
    }

    /// If an entry is in this dictionary it is a dependency.
    private var dependencyEntries: [NID: DependencyEntry]

    private var dependencyEntriesAllComplete: Bool {
        dependencyEntries.allSatisfy { $0.value.isValueComplete }
    }

    private func trackedGetDependency(_ nid: NID, dataNeed: DataNeed) throws(FetchDependencyError) -> Node<UntypedDataValue> {
        guard var entry = dependencyEntries[nid] else {
            logVerbose("creating new dependency entry for \(nid)")
            dependencyEntries[nid] = DependencyEntry(
                nid: nid,
                dataNeed: dataNeed,
                source: source,
                iterator: self
            )
            throw FetchDependencyError.cacheMiss
        }
        defer { dependencyEntries[nid] = entry }

        do {
            return try entry.completeValue(withDataNeed: dataNeed)
        } catch DependencyEntry.IncompleteValueReason.unavailable {
            throw FetchDependencyError.unavailable(nid)
        } catch {
            logDebug("failed to get complete value for \(nid) for reason \(error)")
            throw FetchDependencyError.cacheMiss
        }
    }

    var hasDependencyChangedSinceLastNextResult = true

    /// One of the source's streams for a node ended (`UpdatesEnded`) or failed. Once it has given a
    /// `value`, the last one stays.
    private func recordFailure<Value>(
        for nid: NID, _ error: any Error, without value: KeyPath<DependencyEntry, Value?>
    ) {
        updateEntry(for: nid) { entry in
            guard entry[keyPath: value] == nil, entry.failure == nil else { return false }
            entry.failure = error
            return true
        }
    }

    private struct UpdatesEnded: Error, CustomStringConvertible {
        var description: String { "its updates ended before it was read" }
    }

    private func updateEntry(for nid: NID, change: (inout DependencyEntry) -> Bool) {
        guard var entry = dependencyEntries[nid] else {
            // maybe possible if considering concurrency shenanigans?
            logError("trying to update entry for \(nid) but we don't have a cache entry")
            return
        }
        defer { dependencyEntries[nid] = entry }
        if change(&entry) {
            markSomethingAsChanged()
        }
    }

    private func markSomethingAsChanged() {
        hasDependencyChangedSinceLastNextResult = true
        resumeSomethingUpdatedContinuation()
    }

    private var isWaitingUntilSomethingChanges = false

    /// Wait until something changes
    private func waitUntilSomethingChanges() async throws(CancellationError) {
        assert(somethingUpdatedContinuation == nil)
        assert(!isWaitingUntilSomethingChanges)
        assert(!dependencyEntriesAllComplete || !hasDependencyChangedSinceLastNextResult)
        isWaitingUntilSomethingChanges = true
        defer { isWaitingUntilSomethingChanges = false }
        await withTaskCancellationHandler {
            await withCheckedContinuation { continuation in
                somethingUpdatedContinuation = continuation
            }
        } onCancel: {
            Task { await resumeSomethingUpdatedContinuation() }
        }
        do {
            try Task.checkCancellation()
        } catch is CancellationError {
            throw CancellationError()
        } catch {
            logError(error)
        }
    }

    private var somethingUpdatedContinuation: CheckedContinuation<Void, Never>?

    private func resumeSomethingUpdatedContinuation() {
        if let continuation = somethingUpdatedContinuation {
            continuation.resume()
            somethingUpdatedContinuation = nil
        } else {
            logDebug("nil continuation when trying to resume continuation")
        }
    }
}
