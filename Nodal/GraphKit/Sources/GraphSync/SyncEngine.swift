import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore
import Synchronization

/// Syncs one graph with its place in a bucket: finds and applies what is new
/// there, uploads this device's changes, and keeps its status up to date
/// (docs/storage-sync/discovery-and-upload.md).
///
/// `run` does this until `stop`. A test calls `cycle` and `serveWants` itself
/// instead, one call of each at a time.
public actor SyncEngine {
    /// Why a cycle runs.
    public enum Occasion: Sendable {
        /// Something may have become due. It does only what is.
        case due
        /// The app came to the foreground, or the user asks: nothing waits any
        /// longer for its time.
        case now
        /// The app goes to the background, or the engine is asked to stop: it
        /// only uploads, but that at once.
        case flush
    }

    public enum State: Sendable, Equatable {
        case syncing
        /// The graph's key isn't known, so nothing is sent or received.
        case lacksKey
        /// Something has to end first that isn't for this engine, such as
        /// maintenance.
        case waiting
        /// It isn't known yet that the graph's place in the bucket is this
        /// device's own, so nothing of the graph is sent. If something else is
        /// there, `error` says so (`graph-already-exists`), and only the next
        /// engine looks again.
        case firstSyncPending
        case retired
        /// The configuration names another place than the database, also if the
        /// graph isn't synced. No request is made until the user asks for a move or
        /// a merge, or corrects the configuration.
        case remoteChanged
    }

    public struct Cycle: Sendable {
        public var state = State.waiting
        /// When something becomes due, if the database doesn't change before.
        public var next: ContinuousClock.Instant?
        public var hasDiscovered = false
        /// How many changes were uploaded and announced.
        public var sent = 0
        /// What went wrong, as `sync_state.last_error` says it. The engine tries
        /// again by itself.
        public var errors: [String] = []
        public var error: String? { errors.asOneText }
        /// What the status of the graph doesn't say, since writing it to the database failed: why,
        /// and the `errors`.
        public var unrecorded: String?
        /// The devices whose changes waited for an update of this program and
        /// have now applied, to be shown once.
        public var updatedDevices: Set<DeviceID> = []
    }

    /// What needs the graph's key. It is made only by `KeyFinder`'s answer.
    private struct Parts {
        let remote: RemoteGraph
        let discovery: Discovery
        let uploader: Uploader
        let files: FileUploads
        let transfers: BlobTransfers
        let repair: BucketRepair
    }

    private let lock: EngineLock
    private let store: LogStore
    private let bucket: any ObjectStore
    /// Where the configuration says that the graph is.
    private let place: GraphPlace
    private let remote: SyncRemote
    private let keyFinder: KeyFinder
    private let options: EngineOptions

    private var hasCleanedUp = false
    /// Whether changes that waited for an update of this program were tried.
    private var hasUpdated = false
    private var parts: Parts?
    /// Set while the directory is sealed with another key. Then the engine only
    /// looks at it again, at each discovery.
    private var wrongKey: WrongGraphKey?
    /// Whether the first-sync check has found that this device may not go on.
    private var isPlaceTaken = false

    /// Work that fails apart from the others. What went wrong is said until the
    /// same work succeeds, also by later engines, so the database has these names.
    private enum Work: String, CaseIterable {
        case database, updating, applying, discovery, upload, files, downloads, repair, rejoining
    }
    /// It begins with what the last engine recorded.
    private var problems: [Work: [any Error]] = [:]

    // MARK: Times

    static let quietTime = Duration.seconds(3)
    static let longestWait = Duration.seconds(45)
    static let sizeToUpload: Int64 = 4 * 1_024 * 1_024
    static let shortestInterval = Duration.seconds(30)
    static let longestInterval = Duration.seconds(300)
    static let longestBackoff = Duration.seconds(3_600)
    /// Between two calls of `LogStore.noteTry`. Twice what a cycle takes in which nothing answers
    /// and that also uploads: each request then fails five times after 60 seconds.
    static let longestGap = Duration.seconds(1_800)
    /// launchd ends a service 20 seconds after it asked it to stop.
    static let longestLastUpload = Duration.seconds(15)
    /// How long `completeCycle` waits until the system has told how the device is connected.
    static let longestWaitForConditions = Duration.seconds(1)

    /// Nil when a discovery is due.
    private var nextDiscovery: ContinuousClock.Instant?
    private var interval = SyncEngine.shortestInterval
    private var changeAtDiscovery: Int64?
    /// Whether the database has had the time of a complete listing since the last one was asked for.
    private var hasListed = false
    private var discoveryFailed = false
    /// The retired device whose files are all in the iPhone's own backup.
    private var deviceWithoutMarks: DeviceID?
    /// The request for a look that this cycle has still to answer.
    private var askedLook: Int64?
    private let activity: ActivityReport
    private var isDiskFull = false
    /// See `conditionsChanged` of `BlobTransfers` and `FileUploads`. Until the system has told, as
    /// without a connection.
    private var conditions: DeviceConditions

    /// What there was to send at one moment. A file that is done can make a change
    /// ready, so it counts like a new change.
    private struct Unsent: Equatable {
        var changes: UnsentChanges
        /// The progress of `FileUploads`.
        var files: Int
    }
    /// Unsent changes that no upload has tried, since when, and since when no
    /// more have come.
    private var pending: (
        unsent: Unsent, since: ContinuousClock.Instant, last: ContinuousClock.Instant
    )?
    /// What the last upload kept back, or left out until its files are done.
    private var heldBack: Unsent?
    /// When to try again what was kept back. Nil if all of it waits for files.
    private var nextHeldBack: ContinuousClock.Instant?
    /// Its size, which gives no reason to upload the rest at once.
    private var sizeLeftOut: Int64 = 0
    /// After a failure, nothing is uploaded before this, nor is a status without changes.
    private var nextUpload: ContinuousClock.Instant?
    private var failures = 0
    /// Whether what failed is to be tried once before that, since a person asks.
    private var isUploadAsked = false

    /// After a failure to find the files that the bucket lacks, they aren't looked
    /// for before this.
    private var nextRepair: ContinuousClock.Instant?
    private var repairFailures = 0

    /// - Parameter lock: that of the graph's directory, held as long as this
    ///   exists.
    /// - Parameter bucket: the one that `remote` names.
    /// - Parameter graph: as the configuration names it now, like `remote`. After a
    ///   change, another engine has to take this one's place.
    public init(
        store: LogStore, lock: EngineLock, bucket: any ObjectStore, graph: GraphID,
        remote: SyncRemote, keys: any GraphKeyStore, options: EngineOptions
    ) {
        self.store = store
        self.lock = lock
        self.bucket = bucket
        self.remote = remote
        place = GraphPlace(graph, remote)
        keyFinder = KeyFinder(
            store: store, keyStore: keys, bucket: bucket, prefix: remote.prefix,
            retries: options.retries)
        self.options = options
        conditions = DeviceConditions(isMetered: options.conditions == nil ? false : nil)
        activity = ActivityReport(store, options)
    }

    // MARK: One cycle

    /// Does what is due, and says when to call this again. It stops early only
    /// if its task is cancelled.
    public func cycle(_ occasion: Occasion = .due) async -> Cycle {
        var cycle = Cycle()
        askedLook = nil
        await noteTry()
        await lookAtTheDisk()
        do {
            try await cycleOnce(occasion, &cycle)
            problems[.database] = nil
        } catch {
            if (try? rethrowCancellation(error)) == nil { return cycle }
            if case GraphStoreError.newerSchema = error { newerDatabase = error }
            problems[.database] = [error]
            cycle.next = cycle.next ?? options.now() + Self.shortestInterval
        }
        do {
            try await recordProblems(&cycle)
            // There was no look, since something else is in the way.
            if askedLook != nil { await endLook(problem: cycle.errors.asOneText) }
            if let offset = await bucket.clockOffset() {
                try await store.recordClockOffset(offset)
            }
        } catch {
            let reason = describe(error)
            if (try? rethrowCancellation(error)) != nil {
                cycle.unrecorded = ([reason] + cycle.errors.filter { $0 != reason }).asOneText
            }
            if cycle.errors.isEmpty { cycle.errors = [reason] }
        }
        await noteTry()
        return cycle
    }

    private func noteTry() async {
        if options.leavesOutGaps { try? await store.noteTry(longestGap: Self.longestGap) }
    }

    /// The database can't tell others that the disk has become full, nor always that it has room
    /// again. With room, what failed for the lack of it can work now, and waits no longer.
    ///
    /// The engine's own temporary files don't count. If a sealed file filled the disk and couldn't be
    /// sent, its end would look like new room, and all files would be sealed and sent again at once.
    private func lookAtTheDisk() async {
        let temporary = Self.size(of: options.cache, onVolumeOf: store.directory)
        if store.isDiskFull(besides: temporary) == isDiskFull { return }
        isDiskFull.toggle()
        DarwinNotification.post(Self.startedNotification)
        if !isDiskFull { await endWaits() }
    }

    /// What the files in a directory take of the volume that something else is on.
    static func size(of cache: URL, onVolumeOf directory: URL) -> Int64 {
        guard let id = FileID(cache.path), let other = FileID(directory.path), id.isOnVolume(of: other)
        else { return 0 }
        let keys: Set<URLResourceKey> = [.fileAllocatedSizeKey]
        let files = try? FileManager.default.contentsOfDirectory(
            at: cache, includingPropertiesForKeys: Array(keys))
        return (files ?? []).reduce(0) {
            $0 + Int64((try? $1.resourceValues(forKeys: keys))?.fileAllocatedSize ?? 0)
        }
    }

    private func recordProblems(_ cycle: inout Cycle) async throws {
        let errors = Work.allCases.flatMap { work in
            (problems[work] ?? []).prefix(3).map { (work, describe($0)) }
        }
        cycle.errors = errors.map(\.1)
        try await store.setLastErrors(cycle.errors, kinds: errors.map(\.0.rawValue))
    }

    /// What the last engine recorded. An answer to a request to rejoin isn't work that goes on.
    private func problems(recordedIn state: SyncState) -> [Work: [any Error]] {
        // An older version, or a refused request, records no kinds. Each graph has discoveries.
        let isFitting = state.lastErrorKinds.count == state.lastErrors.count
        var problems: [Work: [any Error]] = [:]
        // Whether the places differ, this engine sees at once.
        for (i, text) in state.lastErrors.enumerated() where !RemoteHasChanged.isOne(text) {
            let work = isFitting ? Work(rawValue: state.lastErrorKinds[i]) : nil
            problems[work ?? .discovery, default: []].append(RecordedProblem(description: text))
        }
        problems[.rejoining] = nil
        return problems
    }

    /// The recorded failures of files that this engine hasn't tried yet.
    private func filesToTry(_ state: SyncState, _ parts: Parts) async -> [any Error] {
        var isAllKnown = nextDiscovery != nil && !discoveryFailed && pending == nil
        if state.repair == .sending, await !parts.repair.knowsFiles { isAllKnown = false }
        var left: [any Error] = []
        for error in problems[.files] ?? [] where error is RecordedProblem {
            if await parts.files.isUntried(namedIn: "\(error)") ?? !isAllKnown { left.append(error) }
        }
        return left
    }

    private func cycleOnce(_ occasion: Occasion, _ cycle: inout Cycle) async throws {
        var state = try await store.syncState()
        if !hasCleanedUp {
            problems = problems(recordedIn: state)
            try await cleanUp()
        }
        if state.maintenance == .rebuilding {
            // Whoever began it held the engine lock, and is gone.
            try await store.rebuildFromLog()
            state = try await store.syncState()
        }
        if !hasUpdated { try await applyChangesThatWaitedForAnUpdate(&cycle) }
        // Whoever retires this device waits for a complete listing. Only once, so that one that
        // fails isn't tried again with each change of the database.
        if state.lastListing != nil {
            hasListed = true
        } else if hasListed {
            (hasListed, nextDiscovery) = (false, nil)
        }
        let nextLook = parts == nil ? nextDiscovery : nil
        if occasion == .now { await endWaits() }
        if occasion != .flush, let asked = state.lookRequested {
            (askedLook, nextDiscovery) = (asked, nil)
        }
        if let change = RemoteHasChanged(store.directory, state, configured: place) {
            // Nor may what runs beside this make a request.
            wants?.cancel()
            await parts?.files.cancelAll()
            cycle.state = .remoteChanged
            // That the first sync was refused still says how the graph can go on.
            let refusal = (problems[.discovery] ?? []).filter {
                describe($0).contains(GraphAlreadyExists.code)
            }
            problems = [.discovery: [change] + refusal]
            return
        }
        // An engine that stops carries out no request.
        if state.isRejoinRequested, !isStopping, !state.isFirstSyncPending,
            state.maintenance == nil || state.maintenance == .joining
        {
            try await rejoin()
            state = try await store.syncState()
        }
        if state.mayConnect, state.isRepairNew {
            try await store.beginRepair()
            await endWaits()
        }
        if state.mayConnect, state.isFirstSyncPending {
            parts = nil
            if !isPlaceTaken, occasion != .flush, isDue(nextDiscovery) {
                try await findKey(nextLook: nextLook)
                state = try await store.syncState()
            }
            if state.isFirstSyncPending {
                if let refusal = problems[.discovery]?.first as? GraphAlreadyExists {
                    try await store.dropRequests(because: "\(refusal)")
                }
                cycle.state = .firstSyncPending
                cycle.next = isPlaceTaken ? nil : nextDiscovery ?? options.now()
                return
            }
        }
        if state.maySync {
            let retirements = isStopping ? [] : try await store.requestedRetirements()
            if parts == nil, occasion == .flush || isDue(nextDiscovery) || !retirements.isEmpty {
                try await findKey(nextLook: nextLook)
            }
            try await retire(retirements)
            state = try await store.syncState()
        }
        if state.maySync {
            if let parts {
                try await store.removeMissingFiles(await parts.files.takeArrived())
                try await sync(parts, occasion, &cycle)
                try await endSendingAnywhere(parts)
                state = try await store.syncState()
                problems[.files] = await filesToTry(state, parts) + parts.files.errors
                problems[.downloads] = await parts.transfers.problem.map { [$0] }
            }
        }
        // What runs beside this ends too.
        if wrongKey != nil || !state.maySync { wants?.cancel() }
        if state.isRetired {
            // A try that ends now would begin the next one, which could mark its file.
            await parts?.files.stop()
            cycle.state = .retired
            problems = [.upload: [DeviceIsRetired()], .rejoining: problems[.rejoining] ?? []]
            try await store.endRetirement(of: nil, error: "\(DeviceIsRetired())")
            return
        }
        if wrongKey != nil || !state.mayUpload { await parts?.files.cancelAll() }
        if state.repair != .sending { problems[.repair] = nil }
        guard state.maySync else {
            // Nothing is tried now that could fail.
            for work in [Work.discovery, .upload, .files, .downloads] { problems[work] = nil }
            return
        }
        cycle.state = parts == nil ? .lacksKey : .syncing
        let upload = parts == nil || wrongKey != nil || !state.mayUpload ? nil : uploadTime() ?? nextUpload
        let repair = state.repair == .sending ? nextRepair : nil
        let discovery = state.isRepairNew ? nil : nextDiscovery
        cycle.next = [discovery ?? options.now(), upload, repair]
            .compactMap(\.self).min()
    }

    /// Whatever waits after a failure, or for its time, is due now.
    private func endWaits() async {
        (nextDiscovery, nextUpload, failures) = (nil, nil, 0)
        (nextRepair, repairFailures) = (nil, 0)
        // What was kept back counts as new.
        heldBack = nil
        await parts?.files.retryNow()
        await parts?.uploader.retryNow()
    }

    /// Whether the graph syncs with the bucket of this engine.
    private func maySync() async throws -> Bool {
        let state = try await store.syncState()
        return state.maySync && state.place == place
    }

    private func isDue(_ time: ContinuousClock.Instant?) -> Bool {
        time.map { $0 <= options.now() } ?? true
    }

    /// What an engine does once, before anything else.
    private func cleanUp() async throws {
        // Only this engine writes to its cache. Other programs store blobs.
        for name in try FileManager.default.contentsOfDirectory(atPath: options.cache.path)
        where ["segment-", "sealed-", "plaintext-"].contains(where: name.hasPrefix) {
            unlink(options.cache.appending(path: name).path)
        }
        store.blobs.deleteTemporaryFiles(olderThan: Date(timeIntervalSinceNow: -86_400))
        try await store.freeDownloads()
        hasCleanedUp = true
    }

    /// Once, but again in the next cycle if the database was locked or can't be
    /// written yet.
    private func applyChangesThatWaitedForAnUpdate(_ cycle: inout Cycle) async throws {
        let updated = await store.applyChangesThatWaitedForAnUpdate()
        cycle.updatedDevices = updated.devices
        if !updated.devices.isEmpty {
            var labels: [String] = []
            for device in updated.devices { labels.append(try await store.label(of: device)) }
            try await store.addNotice(
                .appliedAfterUpdate,
                "changes that waited for an update of this program are applied now. They came from "
                    + "\(labels.sorted().joined(separator: ", ")) (applied-after-update)")
        }
        problems[.updating] = updated.errors
        try Task.checkCancellation()
        try await store.noticeUnreadRepair()
        // A change whose bytes are damaged stays so.
        hasUpdated = updated.isComplete && updated.errors.allSatisfy {
            if case LogStoreError.damagedChange = $0 { true } else { false }
        }
        try await applyPendingChanges()
    }

    private func applyPendingChanges() async throws {
        let settled = await store.applyPendingChanges()
        try Task.checkCancellation()
        problems[.applying] = settled.errors
    }

    /// Before anything is read or written with a key, it must be known to be the
    /// graph's. After a first sync, so must the place in the bucket.
    /// - Parameter nextLook: when it would have been looked for if nothing had asked for that
    ///   earlier, such as a changed configuration. If it fails, that stays.
    private func findKey(nextLook: ContinuousClock.Instant?) async throws {
        let isEarly = !isDue(nextLook)
        isReceiving = true
        defer { isReceiving = false }
        do {
            let keys = try await keyFinder.find()
            try await store.setNotices(.keyNeeded, [])
            let remote = RemoteGraph(
                store: bucket, prefix: self.remote.prefix, keys: keys, retries: options.retries,
                onProgress: { [weak self] in self?.noteProgress() })
            try await makeFirstSyncCheck(remote)
            // It numbers its listings from 1 again. The one before was this engine's, for the device
            // id that it had, or an earlier engine's with the same connection.
            try await store.forgetListings()
            let discovery = Discovery(remote: remote, store: store, options: options)
            let files = FileUploads(
                remote: remote, store: store, options: options, conditions: conditions
            ) { [cycleSignals, fileSignals] in
                cycleSignals.continuation.yield()
                fileSignals.continuation.yield()
            }
            parts = Parts(
                remote: remote, discovery: discovery,
                uploader: Uploader(
                    remote: remote, store: store, files: files, discovery: discovery,
                    options: options),
                files: files,
                transfers: BlobTransfers(
                    remote: remote, store: store, cache: options.cache,
                    requestsInFlight: options.fetchesInFlight, now: options.now,
                    pinnedFiles: options.pinnedFiles, conditions: conditions,
                    problem: problems[.downloads]?.first
                ) { [cycleSignals] in
                    cycleSignals.continuation.yield()
                } filesBegan: { [activity] in activity.filesChanged() },
                repair: BucketRepair(
                    remote: remote, store: store, files: files, mostFiles: options.filesOfRepair))
            // The discovery that is due now says whether the bucket can be read.
            (nextDiscovery, interval) = (nil, Self.shortestInterval)
        } catch {
            try rethrowCancellation(error)
            isPlaceTaken = error is GraphAlreadyExists || error is NewerRemoteFormat
            // That the first sync was refused stands until the bucket gives another answer.
            let isRefused = problems[.discovery]?.contains {
                describe($0).contains(GraphAlreadyExists.code)
            } == true
            if isPlaceTaken || !isRefused { problems[.discovery] = [error] }
            if isEarly {
                nextDiscovery = nextLook
            } else {
                nextDiscovery = options.now() + interval
                interval = min(interval * 2, Self.longestInterval)
            }
            if error as? KeyProblem == .needed {
                try await store.addNotice(.keyNeeded, describe(error))
            }
        }
    }

    /// Notes now and then that parts of uploads get through and that a complete listing gets on,
    /// for programs that wait.
    private nonisolated func noteProgress() {
        let now = options.now()
        progress.withLock { progress in
            if let last = progress.last, now - last < .seconds(30) { return }
            progress.last = now
            progress.note = Task { [store, before = progress.note] in
                await before?.value
                try? await store.noteUploadProgress()
            }
        }
    }

    /// Nothing of the engine has a transaction after this, nor the store because of one. A note gives
    /// up at once if the database isn't free, so this takes no longer than one short write.
    private func endNotes() async { await progress.withLock { $0.note }?.value }

    /// When `noteProgress` noted something last, and what writes that.
    private let progress = Mutex<(last: ContinuousClock.Instant?, note: Task<Void, Never>?)>((nil, nil))

    private func makeFirstSyncCheck(_ place: RemoteGraph) async throws {
        let state = try await store.syncState()
        guard state.isFirstSyncPending else { return }
        switch try await place.claim(for: state.device) {
        case .own: try await store.endFirstSync()
        case .taken(let found):
            throw GraphAlreadyExists(
                graph: state.graph, remote: remote, directory: store.directory, found: found)
        }
    }

    // MARK: Requests

    /// Gives the database a new device id. This engine then begins like a new one.
    private func rejoin() async throws {
        problems[.rejoining] = nil
        if let newer = try await newerDirectory() {
            problems[.rejoining] = [newer]
            return try await store.dropRejoinRequest(because: "\(newer)")
        }
        wants?.cancel()
        // Before anything waits, so that no upload begins for the old id.
        let files = parts?.files
        parts = nil
        await files?.stop()
        await endWaits()
        do {
            guard try await store.becomeNewDevice(isStopped: options.isStopped) else { return }
        } catch is GraphIsStopped {
            return
        }
        (wrongKey, problems) = (nil, [:])
    }

    /// A list of devices that this program can't add the new id to, so that the device
    /// would only stop syncing. Without an answer, the last discovery says. If nobody can
    /// tell, it rejoins.
    private func newerDirectory() async throws -> NewerRemoteFormat? {
        isReceiving = true
        defer { isReceiving = false }
        do {
            let place = RemoteGraph(
                store: bucket, prefix: remote.prefix, keys: try await keyFinder.find(),
                retries: options.retries)
            if case .found(let version) = try await place.directory(),
                case .newerVersion(let number) = version.content
            {
                return .directory(number)
            }
            return nil
        } catch {
            try rethrowCancellation(error)
            return await parts?.discovery.newerDirectory
        }
    }

    /// Retires the devices that the user has asked for. Each request is tried once, and
    /// ends with the retirement or with an error. Only a stop leaves it.
    private func retire(_ devices: [DeviceID]) async throws {
        for device in devices {
            let state = try await store.syncState()
            let isOwn = device == state.device
            if isOwn ? !state.mayRetire : !state.maySync { continue }
            do {
                guard let parts, wrongKey == nil else {
                    throw problems[.discovery]?.first ?? KeyProblem.needed
                }
                if isOwn {
                    try await parts.uploader.retire()
                } else {
                    let status = try await parts.remote.retire(
                        device, by: state.device, at: state.now,
                        isUnclear: state.retiring == device,
                        begin: { [options] in
                            try await store.beginRetirement(
                                of: device, isStopped: options.isStopped)
                        })
                    try await store.record(DeviceRecord(status, seen: Date()))
                }
            } catch is RequestIsGone {
                // The next discovery says how an earlier attempt has ended.
            } catch is GraphIsStopped {
                // The program that asked takes the request back.
            } catch {
                try rethrowCancellation(error)
                // Only the database fails with these. The request stays then.
                if error is GraphStoreError { throw error }
                if !(error is RetirementUnconfirmed) { try await store.forgetRetiring() }
                try await store.endRetirement(
                    of: device, error: try await reason(error, of: device, isOwn: isOwn))
            }
        }
    }

    /// Why a device wasn't retired, for the user.
    private func reason(
        _ error: any Error, of device: DeviceID, isOwn: Bool
    ) async throws -> String {
        let label = try await store.label(of: device)
        let name = isOwn ? "this device" : "the device \(label)"
        switch error {
        case is RetirementUnconfirmed:
            return RetirementUnconfirmed.description(of: name)
        case is DeviceHasNoStatus: return "\(LogStoreError.deviceHasNoStatus(label))"
        default:
            let advice = isOwn
                ? ". To stop syncing without the bucket, run "
                    + shellCommand("ge sync pause", shellQuoted(store.directory.path))
                    + ". Or retire this device from another one" : ""
            return "Couldn't retire \(name): \(describe(error))\(advice) (not-retired)"
        }
    }

    private func sync(
        _ parts: Parts, _ occasion: Occasion, _ cycle: inout Cycle
    ) async throws {
        if occasion != .flush, isDue(nextDiscovery) { try await discover(parts, &cycle) }
        let stage = try await store.syncState().repair
        // Also if something failed right after the end.
        if stage == nil { try await parts.repair.forget() }
        if occasion != .flush, wrongKey == nil, isDue(nextRepair), stage == .sending {
            try await findFilesToRepair(parts)
        }
        try await noticeUnsentChanges()
        guard wrongKey == nil, try await store.syncState().mayUpload else { return }
        let isUploadDue = uploadTime().map { $0 <= options.now() } ?? false
        if isUploadDue || occasion != .due && (pending != nil || heldBack != nil) {
            let progress = await parts.files.progress
            try await upload(parts, &cycle)
            if cycle.sent > 0, occasion != .flush { try await discover(parts, &cycle) }
            if occasion == .flush, nextUpload == nil, try await filesToServe() != nil {
                await parts.files.finishSmall()
                try Task.checkCancellation()
                if await parts.files.progress != progress { try await upload(parts, &cycle) }
            }
        }
        // An upload that is about to come writes the status too.
        guard wrongKey == nil, occasion != .flush,
            isUploadAsked ? uploadTime() == nil : isDue(nextUpload)
        else { return }
        let isRepaired = try await parts.repair.isDone(heldBack: await parts.uploader.heldBack)
        if isRepaired || pending == nil {
            try await tryUpload { _ in
                try await parts.uploader.updateStatus(always: isRepaired)
                if isRepaired { try await parts.repair.finish() }
                problems[.upload] = await parts.uploader.problems
                (nextUpload, failures) = (nil, 0)
            }
        }
    }

    /// What the user let go over any connection is sent, so that later files wait for Wi-Fi again.
    private func endSendingAnywhere(_ parts: Parts) async throws {
        guard let last = try await store.sendingAnywhere(),
            try await store.syncState().repair == nil,
            try await store.unsentCount(through: last, except: await parts.uploader.heldBack) == 0
        else { return }
        // No change waits for these.
        let returned = try await store.returnedFiles()
        if await returned.isSubset(of: parts.files.blocked) { try await store.endSendingAnywhere(last) }
    }

    private func findFilesToRepair(_ parts: Parts) async throws {
        isReceiving = true
        defer { isReceiving = false }
        do {
            try await parts.repair.findFiles()
            (nextRepair, repairFailures, problems[.repair]) = (nil, 0, nil)
        } catch {
            try rethrowCancellation(error)
            problems[.repair] = [error]
            repairFailures += 1
            nextRepair = options.now() + Self.backoff(repairFailures)
        }
    }

    private func discover(_ parts: Parts, _ cycle: inout Cycle) async throws {
        if nextOccasion == .flush {
            // That cycle comes right after this one, and mustn't wait.
            (nextDiscovery, askedLook) = (nil, nil)
            return
        }
        isReceiving = true
        defer { isReceiving = false }
        var (began, problem) = (Int64?.none, String?.none)
        do {
            let state = try await store.syncState()
            // Also one that came during an upload, which this look follows.
            askedLook = state.lookRequested ?? askedLook
            let isRepair = state.repair == .reading
            if isRepair {
                try await parts.repair.beginAgain()
                // What was the rest of an earlier repair isn't that of this one.
                activity.filesChanged()
                await parts.uploader.forgetFailures()
            }
            let report = try await parts.discovery.run(isRepair: isRepair)
            if !report.isListingUnfinished { hasListed = true }
            problems[.discovery] = [report.marksError].compactMap(\.self)
                + report.failures.sorted { $0.key < $1.key }.map(DiscoveryFailure.init)
            if await parts.discovery.hasLostOwnStatus { await parts.uploader.statusIsLost() }
            await parts.files.lookAgain(for: try await store.returnedFiles())
            await parts.transfers.goOn()
            // The bucket can be reached again.
            if discoveryFailed || wrongKey != nil {
                (nextUpload, failures) = (nil, 0)
                (nextRepair, repairFailures) = (nil, 0)
                await parts.uploader.retryNow()
                await parts.files.retryNow(isBucketBack: true, isStable: false)
            }
            (discoveryFailed, wrongKey) = (false, nil)
            cycle.hasDiscovered = true
            if state.isLookOfPerson {
                let hasFailures = await parts.uploader.hasFailures
                isUploadAsked = hasFailures || nextUpload != nil
                if try await filesToServe() != nil { await parts.files.tryOne() }
            }
            if try await store.syncState().isRetired {
                // It has found that out, and has read no further.
                problem = "\(DeviceIsRetired())"
            } else if report.failures.isEmpty {
                began = state.now
            }
        } catch {
            try rethrowCancellation(error)
            wrongKey = error as? WrongGraphKey ?? wrongKey
            problems[.discovery] = [wrongKey, error is WrongGraphKey ? nil : error]
                .compactMap(\.self)
            discoveryFailed = true
        }
        try await applyPendingChanges()
        let newest = try await store.syncState().newestChange
        // Somebody may wait for the listing, and gives up before the longest interval.
        if newest != changeAtDiscovery || !hasListed {
            interval = Self.shortestInterval
        } else if askedLook == nil {
            interval = min(interval * 2, Self.longestInterval)
        }
        changeAtDiscovery = newest
        nextDiscovery = options.now() + interval
        // An upload can follow, and whoever asked doesn't wait for that. What is shown is to say the
        // same as the answer by then. The end of the cycle records it again, with the rest.
        if problems[.discovery]?.isEmpty == false { try? await recordProblems(&cycle) }
        await endLook(began: began, problem: problem ?? problems[.discovery]?.map(describe).asOneText)
    }

    /// Records a look, and answers whoever asked for it. The rest doesn't depend on that. A request
    /// that can't be answered now stays for the next cycle.
    /// - Parameter began: when, if it was complete.
    private func endLook(began: Int64? = nil, problem: String?) async {
        let answer = askedLook.map {
            LookAnswer(request: $0, problem: began != nil ? nil : problem ?? Self.notLooked)
        }
        askedLook = nil
        try? await store.recordLook(began: began, answer: answer)
    }

    private static let notLooked = "the sync service had something else to do first (not-looked)"

    // MARK: When to upload

    private func noticeUnsentChanges() async throws {
        let unsent = Unsent(
            changes: try await store.unsentChanges(),
            files: await parts?.files.progress ?? 0)
        let now = options.now()
        if unsent.changes.count == 0 {
            (pending, heldBack) = (nil, nil)
        } else if unsent == heldBack {
            pending = nil
        } else if pending?.unsent != unsent {
            pending = (unsent, pending?.since ?? now, now)
        }
    }

    /// Nil if there are no changes to upload.
    private func uploadTime() -> ContinuousClock.Instant? {
        let time: ContinuousClock.Instant?
        if let pending {
            time = pending.unsent.changes.size - sizeLeftOut > Self.sizeToUpload
                ? options.now()
                : min(pending.last + Self.quietTime, pending.since + Self.longestWait)
        } else {
            if heldBack == nil { return nil }
            time = nextHeldBack
        }
        if isUploadAsked { return options.now() }
        return time.map { max($0, nextUpload ?? $0) }
    }

    private func upload(_ parts: Parts, _ cycle: inout Cycle) async throws {
        try await tryUpload { isAsked in
            let files = await parts.files.progress
            let report = try await parts.uploader.send(isAsked: isAsked)
            cycle.sent += report.sent
            if report.sent > 0 { await parts.files.endPause() }
            // Changes that came meanwhile wait for their own quiet time.
            let unsent = try await store.unsentChanges()
            (pending, heldBack, nextUpload, failures) = (nil, nil, nil, 0)
            problems[.upload] = await parts.uploader.problems
            // The others are tried soon, also if those that failed come first and always do.
            if report.isCutShort { nextUpload = options.now() + Self.backoff(1) }
            nextHeldBack = await parts.uploader.nextRetry
            sizeLeftOut = await parts.uploader.sizeLeftOut
            let left = report.heldBack + report.waitingForFiles
            if left > 0, unsent.count == min(left, LogStore.mostUnsentCounted) {
                heldBack = Unsent(changes: unsent, files: files)
            }
            try await noticeUnsentChanges()
        }
    }

    /// Of changes or of the status alone.
    /// - Parameter body: gets whether a person asks for it.
    private func tryUpload(_ body: (Bool) async throws -> Void) async throws {
        let (isAsked, wait) = (isUploadAsked, (nextUpload, failures))
        isUploadAsked = false
        // If what a person asks for fails, the wait goes on as it was.
        let isEarly = isAsked && !isDue(nextUpload)
        defer { if isEarly, nextUpload != nil { (nextUpload, failures) = wait } }
        do {
            try await body(isAsked)
        } catch {
            try uploadFailed(error)
        }
    }

    private func uploadFailed(_ error: any Error) throws {
        try rethrowCancellation(error)
        if let error = error as? WrongGraphKey {
            // A discovery finds out when that has ended.
            wrongKey = error
            (problems[.discovery], problems[.upload]) = ([error], nil)
        } else {
            problems[.upload] = [error]
        }
        failures += 1
        nextUpload = options.now() + Self.backoff(failures)
    }

    /// 30 seconds, doubling up to an hour.
    private static func backoff(_ failures: Int) -> Duration {
        min(.seconds(30 * (1 << min(max(failures, 1) - 1, 7))), longestBackoff)
    }

    // MARK: Blobs

    /// Downloads the blobs that programs want. It can run beside `cycle`.
    /// - Returns: when to call this again because of blobs that failed.
    public func serveWants() async throws -> ContinuousClock.Instant? {
        if isStopping { return nil }
        let task = Task { () async throws -> ContinuousClock.Instant? in
            let state = try await store.syncState()
            if state.isRetired {
                try await store.refuseWants("\(DeviceIsRetired())")
                try await store.freeDownloads()
                if deviceWithoutMarks != state.device {
                    // What was under way when that was recorded can have marked files since. No
                    // download is any more, as this runs after the call before it.
                    await parts?.files.stop()
                    try store.blobs.markNoneAsInBucket()
                    deviceWithoutMarks = state.device
                }
                return nil
            }
            guard try await maySync(), let parts, wrongKey == nil else {
                // Such as no key, or no connection to find it with, also before the first sync.
                // Who waits is to know at once.
                // What the last engine recorded can be over, until this one has tried too.
                let hasTried = nextDiscovery != nil
                if let problem = wrongKey
                    ?? problems[.discovery]?.first(where: { hasTried || !($0 is RecordedProblem) })
                {
                    try await store.refuseWants("\(problem)", ofClients: true)
                }
                return nil
            }
            return try await parts.transfers.serveWants()
        }
        wants = task
        defer { wants = nil }
        do {
            return try await withTaskCancellationHandler {
                try await task.value
            } onCancel: {
                task.cancel()
            }
        } catch is CancellationError where !Task.isCancelled {
            return nil  // a cycle found that nothing may be downloaded any more
        }
    }

    /// What `serveWants` does now. A cycle ends it.
    private var wants: Task<ContinuousClock.Instant?, any Error>?

    /// Uploads the files that changes wait for, until nothing is due any more. A
    /// cycle has to follow to send the changes. It can run beside `cycle`.
    /// - Returns: when to call this again because of files that failed.
    public func serveFiles() async throws -> ContinuousClock.Instant? {
        while !Task.isCancelled, let (files, isBusy, next) = try await startFiles() {
            if !isBusy { return next }
            await files.finishStarted()
        }
        return nil
    }

    /// Begins with the files that are due. Nil if nothing may be uploaded.
    /// - Returns: also whether any were in flight then.
    private func startFiles() async throws
        -> (files: FileUploads, isBusy: Bool, next: ContinuousClock.Instant?)?
    {
        guard let files = try await filesToServe() else { return nil }
        try await files.followPermission()
        let (isBusy, next) = await files.startDue()
        // A cycle can have found that meanwhile, and ended what ran before.
        if try await filesToServe() != nil { return (files, isBusy, next) }
        await files.cancelAll()
        return nil
    }

    /// - Returns: whether that got anywhere, so that a cycle can follow.
    private func serveSmallFiles() async throws -> Bool {
        guard let files = try await filesToServe() else { return false }
        let progress = await files.progress
        await files.finishSmall()
        return await files.progress != progress
    }

    private func filesToServe() async throws -> FileUploads? {
        guard let parts, wrongKey == nil else { return nil }
        let state = try await store.syncState()
        guard state.mayUpload, state.place == place else { return nil }
        if state.repair != nil, await !parts.repair.knowsFiles { return nil }
        return parts.files
    }

    /// Cycles of this occasion, with the files between them, until neither has
    /// anything to do that it can do now. For a program that doesn't `run` the
    /// engine. With one fetch and one file in flight, the requests always have
    /// the same order.
    ///
    /// If that never ends, because something fails again in every round, it stops
    /// after far more rounds than all changes can need. If it leaves something that
    /// was there at its beginning, without a reason that the user is told, the
    /// result has an error, which is recorded too. It looks for that with `.now`,
    /// and whenever it stops so.
    ///
    /// Throws `CancellationError` if it is cancelled.
    public func completeCycle(_ occasion: Occasion = .now) async throws -> Cycle {
        let following = await followConditions()
        let result: Result<Cycle, any Error>
        do { result = .success(try await runRounds(occasion)) } catch { result = .failure(error) }
        following?.cancel()
        await following?.value
        await endNotes()
        return try result.get()
    }

    /// `completeCycle` without its end.
    private func runRounds(_ occasion: Occasion) async throws -> Cycle {
        // If it can't be read, the cycle says why.
        let newest = try? await store.syncState().newestChange
        // Without a failure, a few do all, since each does what is known.
        var rounds = 20 + (newest ?? 0) / 1_000
        var isCutOff = false
        var last = parts?.files
        var progress = await last?.progress ?? 0
        var cycle = await cycle(occasion)
        // The time can end during a large file, and until then a note is to be sent. A flush has done
        // that already.
        var isSmallFirst = occasion == .now
        while let files = parts?.files {
            if rounds == 0 { isCutOff = true; break }
            rounds -= 1
            // The device has rejoined, or reached the bucket for the first time.
            if files !== last { (last, progress) = (files, 0) }
            let doneOfRepair = await files.doneOfRepair
            var isServed = false
            if isSmallFirst { (isServed, isSmallFirst) = (try await serveSmallFiles(), false) }
            if !isServed { _ = try await serveFiles() }
            let now = await files.progress
            if now == progress { break }
            progress = now
            var next = await self.cycle(occasion)
            next.sent += cycle.sent
            next.hasDiscovered = next.hasDiscovered || cycle.hasDiscovered
            next.updatedDevices.formUnion(cycle.updatedDevices)
            cycle = next
            // A repair takes some of its files at a time, and each only once.
            if await files.doneOfRepair != doneOfRepair { rounds += 1 }
        }
        try Task.checkCancellation()
        // Why files don't come says nothing about what is left to send.
        let isSaid = cycle.errors.count > problems[.downloads]?.count ?? 0
        if cycle.state == .syncing, !isSaid, occasion == .now || isCutOff,
            try await leavesSomething(through: newest ?? .max)
        {
            // If files failed as before in the last round, no cycle followed that says so.
            let failures = await parts?.files.errors ?? []
            // It goes when the next upload succeeds, like an error of one.
            if failures.isEmpty { problems[.upload] = [NotAllSent()] } else { problems[.files] = failures }
            try await recordProblems(&cycle)
        }
        return cycle
    }

    /// Whether something isn't sent, and nothing tells the user why.
    /// - Parameter newest: later changes wait for the next call.
    private func leavesSomething(through newest: Int64) async throws -> Bool {
        let state = try await store.syncState()
        // The next call serves a request that came meanwhile, and the user sees it.
        if state.isRejoinRequested || state.isRepairNew || options.isStopped() { return false }
        // Each of these has a notice.
        let refused = await parts?.uploader.heldBack ?? []
        if state.repair != nil {
            return try await parts?.repair.onlyWaitsForWiFi(heldBack: refused) != true
        }
        // The status says of these that they wait for Wi-Fi.
        let held = await parts?.files.changesHeld ?? []
        return try await store.unsentCount(through: newest, except: refused.union(held)) > 0
    }

    /// Goes by how the device is connected until the task is cancelled.
    /// - Returns: once the system has told that, or hasn't for a while.
    private func followConditions() async -> Task<Void, Never>? {
        guard let conditions = options.conditions else { return nil }
        let (answers, answer) = AsyncStream.makeStream(of: Void.self)
        let following = Task {
            for await now in conditions() {
                await conditionsChanged(now)
                answer.yield()
            }
        }
        let limit = Task { [sleep = options.sleep] in
            try? await sleep(Self.longestWaitForConditions)
            answer.finish()
        }
        for await _ in answers { break }
        limit.cancel()
        return following
    }

    // MARK: Running

    // Nobody waits for the tasks that only sleep. They outlast the engine for a moment, so they don't
    // hold its options: `didCycle` can hold the store, and the graph is to be free once `run` is over.

    private let cycleSignals = AsyncStream.makeStream(
        of: Void.self, bufferingPolicy: .bufferingNewest(1))
    private let wantSignals = AsyncStream.makeStream(
        of: Void.self, bufferingPolicy: .bufferingNewest(1))
    private let fileSignals = AsyncStream.makeStream(
        of: Void.self, bufferingPolicy: .bufferingNewest(1))
    private var nextOccasion = Occasion.now
    private var isStopping = false
    /// Whether the cycle waits for the bucket without sending anything.
    private var isReceiving = false
    private var current: Task<Cycle, Never>?

    /// Why `run` ended by itself: a newer program has changed the database, and an engine that
    /// knows it has to take this one's place.
    public private(set) var newerDatabase: (any Error)?

    /// The Darwin notification that every engine posts when it begins to run, since it may then
    /// have nothing to write, and when the disk becomes full or has room again. That one ends shows
    /// in its lock.
    public static let startedNotification = "io.github.lehmacdj.graph.engine-started"

    /// Syncs until `stop` has uploaded what is left, or the task is cancelled, or until there
    /// is a `newerDatabase`. To be called once.
    public func run() async {
        DarwinNotification.post(Self.startedNotification)
        let changes = await store.changes()
        await withTaskGroup(of: Void.self) { group in
            group.addTask { [cycleSignals, wantSignals] in
                for await _ in changes {
                    cycleSignals.continuation.yield()
                    wantSignals.continuation.yield()
                }
            }
            group.addTask { await self.runWants() }
            group.addTask { await self.runFiles() }
            group.addTask { [activity] in
                await activity.run {
                    let parts = await self.parts
                    let waiting = try? await parts?.transfers.waiting
                    return EngineActivity(
                        sending: await parts?.files.activity, receiving: await parts?.transfers.activity,
                        held: try? await self.whatIsHeld(),
                        waitingForWiFi: waiting?.forWiFi, waitingForPower: waiting?.forPower)
                }
            }
            if let conditions = options.conditions {
                group.addTask {
                    for await now in conditions() { await self.conditionsChanged(now) }
                }
            }
            await runCycles()
            group.cancelAll()
        }
        await parts?.files.stop()
        await endNotes()
    }

    func whatIsHeld() async throws -> EngineActivity.Held? {
        guard let parts else { return nil }
        // While a repair reads the bucket, no file begins, which would follow it too.
        try await parts.files.followPermission()
        guard var held = await parts.files.activityOfHeld else { return nil }
        if try await store.syncState().repair == .sending {
            held.isRestOfRepair = try await parts.repair.onlyWaitsForWiFi(
                heldBack: await parts.uploader.heldBack)
        }
        return held
    }

    private func conditionsChanged(_ conditions: DeviceConditions) async {
        self.conditions = conditions
        await parts?.transfers.conditionsChanged(conditions)
        await parts?.files.conditionsChanged(conditions)
        activity.filesChanged()
        wantSignals.continuation.yield()
        fileSignals.continuation.yield()
    }

    /// Makes the next cycle one of this occasion. A flush doesn't wait for a
    /// discovery, which is cut short and begins again afterwards.
    public func wake(_ occasion: Occasion) {
        nextOccasion = occasion
        if occasion == .flush, isReceiving { current?.cancel() }
        cycleSignals.continuation.yield()
    }

    /// Ends `run` after one more upload of what isn't sent, for which it has 15
    /// seconds. What it was doing is cut short, but not by a second call.
    public func stop() {
        if isStopping { return }
        isStopping = true
        current?.cancel()
        // What is left to send doesn't share the connection with downloads.
        wants?.cancel()
        cycleSignals.continuation.yield()
    }

    private func runCycles() async {
        cycleSignals.continuation.yield()
        var timer: Task<Void, any Error>?
        defer { timer?.cancel() }
        for await _ in cycleSignals.stream {
            timer?.cancel()
            let isLast = isStopping
            if isLast { await parts?.files.stop() }
            let occasion = isLast ? .flush : nextOccasion
            nextOccasion = .due
            let task = Task { [options] in
                let cycle = await self.cycle(occasion)
                await options.didCycle(cycle)
                return cycle
            }
            current = task
            let limit = !isLast ? nil : Task { [sleep = options.sleep] in
                try await sleep(Self.longestLastUpload)
                task.cancel()
            }
            defer { limit?.cancel() }
            let cycle = await withTaskCancellationHandler {
                await task.value
            } onCancel: {
                task.cancel()
            }
            current = nil
            if isLast || newerDatabase != nil { return }
            try? await activity.setNextTry(in: await nextTry(after: cycle).map { $0 - options.now() })
            wantSignals.continuation.yield()
            fileSignals.continuation.yield()
            timer = alarm(cycle.next, cycleSignals.continuation)
        }
    }

    /// When something is tried again that has failed. Nil if nothing has, or if only the user can help.
    private func nextTry(after cycle: Cycle) async -> ContinuousClock.Instant? {
        if cycle.next == nil { return nil }
        var times: [ContinuousClock.Instant?] = []
        for (work, errors) in problems where !errors.isEmpty {
            switch work {
            case .database, .updating, .applying: times.append(cycle.next)
            case .discovery: times.append(nextDiscovery)
            case .downloads: times.append(await parts?.transfers.nextRetry ?? nextDiscovery)
            case .upload: times.append(uploadTime() ?? nextUpload)
            case .files: times.append(await parts?.files.nextRetry)
            case .repair: times.append(nextRepair)
            case .rejoining: break
            }
        }
        return times.compactMap(\.self).min()
    }

    private func runWants() async {
        var timer: Task<Void, any Error>?
        defer { timer?.cancel() }
        for await _ in wantSignals.stream {
            timer?.cancel()
            // What went wrong with a file is recorded with its want, and a cycle says why
            // pinned files don't come. So only the database can fail here, and on a retired device
            // a file that can't be taken into the backup. Both are tried again after each cycle.
            timer = alarm(try? await serveWants(), wantSignals.continuation)
            activity.filesChanged()
        }
    }

    /// Begins with files, and doesn't wait for them: each that ends gives a
    /// signal, here and to the cycles.
    private func runFiles() async {
        var timer: Task<Void, any Error>?
        defer { timer?.cancel() }
        for await _ in fileSignals.stream {
            timer?.cancel()
            // Only the database can fail here. Each cycle gives a signal too.
            let started = try? await startFiles()
            activity.filesChanged()
            timer = alarm(started?.next, fileSignals.continuation)
        }
    }

    private func alarm(
        _ time: ContinuousClock.Instant?, _ signal: AsyncStream<Void>.Continuation
    ) -> Task<Void, any Error>? {
        guard let time else { return nil }
        return Task { [sleep = options.sleep, now = options.now] in
            try await sleep(max(.zero, time - now()))
            signal.yield()
        }
    }
}

/// A call of `completeCycle` leaves something without another reason.
struct NotAllSent: Error, CustomStringConvertible {
    var description: String {
        "Not everything could be sent to the bucket this time. The next sync goes on with it "
            + "(not-all-sent)"
    }

    static func isOne(_ error: String) -> Bool { error.hasSuffix("(not-all-sent)") }
}

/// What the engine before this one recorded.
private struct RecordedProblem: Error, CustomStringConvertible {
    var description: String
}

/// An object that a discovery couldn't read. The next one tries again.
private struct DiscoveryFailure: Error, CustomStringConvertible {
    var description: String

    init(_ object: String, _ reason: String) {
        description = "Couldn't read \(object) from the bucket: \(reason)"
    }
}
