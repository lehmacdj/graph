import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore

/// Uploads the files that unsent changes name, several at a time and beside the
/// cycle, so that a large one holds up neither discovery nor other changes
/// (docs/storage-sync/blobs.md, Uploading). `Uploader` says what it needs,
/// and takes a change into a segment only once all its files are settled.
///
/// It lives only in memory: after a restart, each file is looked for in the
/// bucket again. During a repair, it goes by the listing of the bucket's files,
/// and also uploads those that `BucketRepair` finds missing.
actor FileUploads {
    private let remote: RemoteGraph
    private let store: LogStore
    private var blobs: ContentStore { store.blobs }
    private let options: EngineOptions
    /// Called whenever a file has been settled or has failed.
    private let onProgress: @Sendable () -> Void

    private typealias File = FilesToUpload.File
    private typealias Outcome = File.Outcome
    private typealias Failure = File.Failure

    private var files = FilesToUpload()
    /// Grows whenever a file is settled, or fails for a new reason that the user
    /// is to be told.
    private(set) var progress = 0
    /// Files of the repair that neither the bucket nor this device has.
    private(set) var missingOfRepair: Set<ContentHash> = []
    /// How many files a repair has waited for and no longer does. Never goes back.
    private(set) var doneOfRepair = 0
    /// Files that the bucket has got since `takeArrived` was called.
    private var arrived: Set<ContentHash> = []
    private var isStopped = false
    private var countOfFailures = 0
    /// The last change that the uploader knew when it last looked for what to send.
    private var newestChange: Int64 = 0
    private var brake = Brake()
    /// See `conditionsChanged`.
    private var conditions: DeviceConditions
    /// Those in flight that were cut short to wait for another connection.
    private var cut: Set<ContentHash> = []

    /// While the bucket takes no files, not each of them is tried: that would read, seal and send
    /// all of them again and again.
    private struct Brake {
        /// The first that failed since one got there, for reasons that aren't about one file. If
        /// only one or two fail again and again, it can still be because of them, and their own
        /// waits are enough.
        private var failed: Set<ContentHash> = []
        /// How many pauses there were, and when the last one ends. After it, as many files are tried
        /// as may be in flight, since some of them can be those that always fail.
        private var pauses = 0
        var end: ContinuousClock.Instant?
        /// Those in flight that began meanwhile, to find out whether the bucket takes files again.
        /// Others can take any time, and say nothing of that.
        var tries: Set<ContentHash> = []
        /// Those that came since the pause began or such a try failed. One of them is tried at once:
        /// what paused can be a few files that always fail. Others are older than `newest`, also if
        /// they are only named now, as in a first upload.
        var new: Set<ContentHash> = []
        var newest = Int64.max

        var isOn: Bool { failed.count >= Uploader.failuresInARow }
        /// Whether somebody ended the pauses, and the bucket has taken no file since.
        var wasOn = false
        var isRefusing: Bool { isOn || wasOn }

        func isPause(at now: ContinuousClock.Instant) -> Bool { end.map { $0 > now } ?? false }

        /// Those that fail during the pause don't make it longer.
        mutating func addFailure(
            of hash: ContentHash, wasTry: Bool, at now: ContinuousClock.Instant, newest: Int64
        ) {
            if !isOn { failed.insert(hash) }
            if !isOn { return }
            if wasTry || self.newest == .max { (new, self.newest) = ([], newest) }
            if isPause(at: now) { return }
            end = now + FileUploads.backoff(pauses)
            pauses += 1
        }
    }

    /// - Parameter conditions: see `conditionsChanged`.
    init(
        remote: RemoteGraph, store: LogStore, options: EngineOptions,
        conditions: DeviceConditions = DeviceConditions(isMetered: false),
        onProgress: @escaping @Sendable () -> Void = {}
    ) {
        self.remote = remote
        self.store = store
        self.options = options
        self.conditions = conditions
        self.onProgress = onProgress
    }

    // MARK: Waiting for Wi-Fi

    /// Large files wait while the connection is metered or nobody knows how the device is connected,
    /// unless the user lets them go. What goes up over a connection that becomes metered is cut
    /// short. If there is no connection any more, the request fails by itself.
    func conditionsChanged(_ conditions: DeviceConditions) async {
        self.conditions = conditions
        follow(try? await store.sendingAnywhere())
    }

    /// The user may have let some go since, or taken that back.
    func followPermission() async throws {
        if files.held.isEmpty && files.inFlight.isEmpty { return }
        follow(try await store.sendingAnywhere())
    }

    private func follow(_ permission: Int64?) {
        if conditions.isMetered == true {
            for hash in files.inFlight where mustWait(files[hash]!, permission) {
                cut.insert(hash)
                files[hash]!.isHeld = true
                files[hash]!.upload?.cancel()
            }
        }
        for hash in files.held where !mustWait(files[hash]!, permission) {
            files[hash]!.isHeld = false
        }
    }

    /// - Parameter permission: that of `LogStore.sendingAnywhere`. It is also for files that no change
    ///   waits for, since they were here before it or came back to a change from before it.
    private func mustWait(_ file: File, _ permission: Int64?) -> Bool {
        if conditions.isMetered == false || file.size <= options.largestUnaskedUpload { return false }
        return permission.map { file.first > $0 && file.first != .max } ?? true
    }

    /// What waits for Wi-Fi. What is held otherwise is about to go.
    var activityOfHeld: EngineActivity.Held? {
        let total = files.totalOfHeld
        if isStopped || conditions.isMetered == false || total.files == 0 { return nil }
        return EngineActivity.Held(changes: changesHeld.count, files: total.files, size: total.bytes)
    }

    /// The changes that wait for a held file.
    var changesHeld: Set<Int64> { files.held.reduce(into: []) { $0.formUnion(files[$1]!.changes) } }

    /// How many held files the repair waits for.
    var countOfRepairHeld: Int { files.held.count { files[$0]!.isOfRepair } }

    /// The bucket lacks the file, and the connection isn't one for it.
    private struct WaitsForWiFi: Error {}

    // MARK: For the uploader

    /// What is known at one moment.
    struct Snapshot: Sendable {
        /// Files that are in the bucket, or that nobody here has.
        var settled: Set<ContentHash> = []
        var missing: Set<ContentHash> = []
        /// The changes that wait for a file.
        var waiting: Set<Int64> = []
        /// Those among them whose file can't be uploaded, and why.
        var blocked: [Int64: String] = [:]
    }

    func snapshot() -> Snapshot {
        var snapshot = Snapshot()
        for (hash, file) in files.all {
            if let outcome = file.outcome {
                snapshot.settled.insert(hash)
                if outcome == .missing { snapshot.missing.insert(hash) }
                continue
            }
            snapshot.waiting.formUnion(file.changes)
            guard let failure = file.failure, !failure.isTemporary else { continue }
            for change in file.changes {
                // Always the same one of several, so that the notice stays.
                snapshot.blocked[change] = [snapshot.blocked[change], failure.description]
                    .compactMap(\.self).min()
            }
        }
        return snapshot
    }

    /// The uploader begins to look for what to send, up to this change.
    func willSend(through newest: Int64) { newestChange = max(newestChange, newest) }

    /// A change that can be sent once these are settled.
    func add(_ change: Int64, waitingFor hashes: Set<ContentHash>) async throws {
        willSend(through: change)
        for hash in hashes {
            let isListed = try await store.hasListedBlob(tag(hash)) == true
            var file = files[hash] ?? File(size: size(of: hash), first: change)
            file.changes.insert(change)
            file.first = min(file.first, change)
            if isListed, file.isIdle {
                try blobs.markAsInBucket(hash, true)
                file.outcome = .inBucket
                progress += 1
            }
            files[hash] = file
            if brake.isOn, file.first > brake.newest { brake.new.insert(hash) }
        }
    }

    private func tag(_ hash: ContentHash) -> BlobTag { remote.keys.blobTag(hash) }

    /// Looks here once more for files that were missing.
    /// - Returns: those that are here now, or can't be read. They are uploaded like
    ///   others once a change is added that waits for them.
    func returned(among missing: Set<ContentHash>) -> Set<ContentHash> {
        let returned = missing.filter { (try? blobs.isIntact($0)) ?? true }
        for hash in returned where files[hash]?.outcome == .missing {
            files[hash]!.outcome = nil
            files[hash]!.size = size(of: hash)
        }
        return returned
    }

    private func size(of hash: ContentHash) -> Int64 {
        var info = stat()
        return stat(blobs.url(for: hash).path, &info) == 0 ? Int64(info.st_size) : 0
    }

    /// They go into a segment now. If that isn't sent, they are looked for again.
    func forget(_ hashes: Set<ContentHash>) {
        for hash in hashes where files[hash]?.outcome != nil { files[hash] = nil }
    }

    // MARK: For the repair

    /// Forgets which files the bucket has, since it may have lost them. What waits for Wi-Fi goes on
    /// waiting: no file is tried before `followListing`, which can take longer than anyone waits for
    /// the engine, and until then nothing else would say what is in the way.
    func beginAgain() async {
        await cancelAll()
        for (hash, file) in files.all {
            var file = file
            file.isHeld = files.held.contains(hash)
            (file.outcome, file.isOfRepair) = (nil, false)
            files[hash] = file.changes.isEmpty && !file.isHeld ? nil : file
        }
        missingOfRepair = []
    }

    /// The bucket's files are listed. One that waits for Wi-Fi may be there by now.
    func followListing() async throws {
        for hash in files.held where try await store.hasListedBlob(tag(hash)) == true {
            files[hash]?.isHeld = false
        }
    }

    func endRepair() { missingOfRepair = [] }

    /// A file that a change names and that the bucket lacks.
    func addForRepair(_ hash: ContentHash, of change: Int64) {
        var file = files[hash] ?? File(size: size(of: hash), first: change)
        file.first = min(file.first, change)
        file.isOfRepair = true
        files[hash] = file
        settleRepair(of: hash)
    }

    private func settleRepair(of hash: ContentHash) {
        guard let file = files[hash], file.isOfRepair, let outcome = file.outcome else { return }
        if outcome == .missing { missingOfRepair.insert(hash) }
        files[hash]?.isOfRepair = false
        doneOfRepair += 1
        // The listing knows it now.
        if file.changes.isEmpty { files[hash] = nil }
    }

    /// How many files the repair waits for.
    var countOfRepair: Int { files.ofRepair.count }

    /// Files of the repair that can't be uploaded, each with a change that names
    /// it.
    var blockedOfRepair: [ContentHash: Int64] {
        files.failures.filter { files.ofRepair.contains($0.key) && !$0.value.failure.isTemporary }
            .mapValues(\.first)
    }

    /// Files that this device has and can't upload.
    var blocked: Set<ContentHash> {
        Set(files.failures.filter { !$0.value.failure.isTemporary }.keys)
    }

    /// The repair no longer waits for these. The changes that name them do.
    func leaveToChanges(_ blocked: [ContentHash: Int64]) {
        for (hash, change) in blocked where files[hash]?.isOfRepair == true {
            files[hash]?.isOfRepair = false
            files[hash]?.changes.insert(change)
            doneOfRepair += 1
            progress += 1
        }
    }

    // MARK: For the engine

    /// Uploads those of these files that are here now, although no change waits for
    /// them.
    func lookAgain(for missing: Set<ContentHash>) {
        for hash in missing where files[hash] == nil && blobs.contains(hash) {
            files[hash] = File(size: size(of: hash), first: .max)
        }
    }

    /// The files that the bucket has got since the last call.
    func takeArrived() -> Set<ContentHash> {
        defer { arrived = [] }
        for hash in files.unneeded { files[hash] = nil }
        return arrived
    }

    /// Failures that aren't about one file, and that aren't over.
    var errors: [any Error] {
        let now = options.now()
        return files.failures
            .filter { $1.failure.isTemporary && stands(files[$0]!, at: now) }
            .values.sorted { $0.first < $1.first }.map(\.failure)
    }

    /// Whether the failure of a file still says something. While the bucket takes files, one that
    /// failed waits behind all others, which can take days. If it fails again and again, that stands
    /// also while it is tried: the time since when something fails would begin anew with each gap.
    private func stands(_ file: File, at now: ContinuousClock.Instant) -> Bool {
        brake.isRefusing || file.failuresInARow >= Uploader.failuresInARow
            || file.firstRetry.map { $0 > now } == true
    }

    /// Whether the file that a recorded failure names hasn't been tried here. Nil if none of the
    /// files here is meant.
    func isUntried(namedIn text: String) -> Bool? {
        text.matches(of: /[0-9a-f]{64}/).lazy
            .compactMap { [files] in ContentHash(hex: String($0.output)).flatMap { files[$0] } }
            .first.map { $0.outcome == nil && $0.failure == nil && !$0.isHeld }
    }

    /// When the next file that failed is to be tried again. One that is due
    /// already only waits for others to end.
    var nextRetry: ContinuousClock.Instant? { nextRetry(after: options.now()) }

    private func nextRetry(after now: ContinuousClock.Instant) -> ContinuousClock.Instant? {
        let retry = files.nextRetry(after: now)
        guard let end = brake.end, end > now else { return retry }
        return files.next(at: now) == nil ? retry.map { max($0, end) } : end
    }

    /// The bucket has taken a segment, so files may be tried.
    func endPause() { brake.end = nil }

    /// Begins with one file although a pause or its own wait isn't over, since a person asks, who
    /// may have corrected the bucket. If it fails, both go on as they were. Otherwise all may go.
    /// One that isn't sent, since the bucket has it or this device no longer does, doesn't tell, so
    /// another one follows.
    func tryOne() {
        let now = options.now()
        if isStopped || isTrying || files.inFlight.count >= options.filesInFlight { return }
        // It begins anyway.
        if nextToStart(at: now) != nil { return }
        if let hash = files.nextOrWaiting(at: now) { start(hash, isExtra: true) }
    }

    /// Forgets the waits after failures.
    /// - Parameter isBucketBack: whether the failures are over too.
    /// - Parameter isStable: whether the connection may hold for a file that was cut off.
    func retryNow(isBucketBack: Bool = false, isStable: Bool = true) {
        brake = Brake(wasOn: brake.isRefusing && !isBucketBack)
        for (hash, file) in files.all where file.failure != nil || file.failures > 0 {
            if file.wasCutOff, !isStable { continue }
            var file = file
            (file.failures, file.retry, file.wasCutOff) = (0, nil, false)
            if isBucketBack { (file.failuresInARow, file.firstRetry) = (0, nil) }
            files[hash] = file
        }
    }

    /// Each upload is sealed into a file of its own first. Of files that are
    /// larger than this, only one is uploaded at a time, and the others pass it.
    static let largeSize: Int64 = 16 * 1_024 * 1_024

    /// What is under way, with all that waits. Nil while nothing is.
    var activity: EngineActivity.Files? {
        if files.inFlight.isEmpty { return nil }
        var sent = files.done.bytes
        var large: [EngineActivity.File] = []
        for hash in files.inFlight.sorted() {
            guard let file = files[hash] else { continue }
            // An envelope is a little larger than its content.
            let size = EngineActivity.Size(done: min(file.sent?.bytes ?? 0, file.size), all: file.size)
            sent += size.done
            if file.size > Self.smallSize { large.append(.init(hash: hash.hex, size: size)) }
        }
        let (left, held) = (files.left, files.totalOfHeld)
        return EngineActivity.Files(
            done: files.done.files, all: files.done.files + left.files - held.files,
            size: .init(done: sent, all: files.done.bytes + left.bytes - held.bytes), large: large)
    }

    /// Begins with as many files as may be in flight. To be called again after
    /// each progress.
    /// - Returns: whether any are in flight, and when to call this again although none has ended.
    ///   That is as of the same moment, since a file that becomes due right after it would
    ///   otherwise be forgotten.
    @discardableResult
    func startDue() -> (isBusy: Bool, next: ContinuousClock.Instant?) {
        guard !isStopped else { return (!files.inFlight.isEmpty, nil) }
        // Between two large files, none is in flight. A file that can't be read may stay for ever, and
        // one that waits for Wi-Fi for days.
        if files.inFlight.isEmpty, files.left.files - files.held.count == blocked.count {
            files.done = .init()
        }
        let now = options.now()
        while let next = nextToStart(at: now) { start(next) }
        return (!files.inFlight.isEmpty, nextRetry(after: now))
    }

    private func nextToStart(at now: ContinuousClock.Instant) -> ContentHash? {
        if files.inFlight.count >= options.filesInFlight { return nil }
        if !brake.isOn { return files.next(at: now) }
        if brake.isPause(at: now) {
            if isTrying { return nil }
            let hasLarge = files.inFlight.contains { files[$0]!.isLarge }
            return brake.new.lazy.compactMap { [files] hash in files[hash].map { (hash, $0) } }
                .filter { $1.isWaiting && $1.failure == nil && !(hasLarge && $1.isLarge) }
                .min { ($0.1.size, $0.1.first) < ($1.1.size, $1.1.first) }?.0
        }
        return files.next(at: now, isSmallFirst: true)
    }

    /// A large one can take hours, so a smaller one is tried beside it.
    private var isTrying: Bool { brake.tries.contains { files[$0]?.isLarge == false } }

    /// Waits for all in flight.
    func finishStarted() async {
        await Self.wait(for: files.inFlight.compactMap { files[$0]?.upload })
    }

    static let smallSize: Int64 = 1_024 * 1_024
    static let smallFilesInFlush: (count: Int, size: Int64) = (200, 8 * 1_024 * 1_024)

    /// Uploads the first small files at once, beside those in flight, since a
    /// flush sends also a longer note. It doesn't wait for large files, nor for the end of a pause,
    /// but stops where the bucket takes none.
    func finishSmall() async {
        var size: Int64 = 0
        let small = files.all.filter { $0.value.outcome == nil && $0.value.size <= Self.smallSize }
            .sorted {
                ($0.value.lastFailure, $0.value.first, $0.key)
                    < ($1.value.lastFailure, $1.value.first, $1.key)
            }
            .prefix(Self.smallFilesInFlush.count)
            .prefix { size += $0.value.size; return size <= Self.smallFilesInFlush.size }
            .map(\.key)
        for from in stride(from: 0, to: small.count, by: options.filesInFlight) {
            if Task.isCancelled { return }
            let some = small[from..<min(from + options.filesInFlight, small.count)]
            for hash in some where files[hash]?.isWaiting == true { start(hash) }
            await Self.wait(for: some.compactMap { files[$0]?.upload })
            if brake.isOn { return }
        }
    }

    /// Cuts short what is in flight. Those files wait again.
    func cancelAll() async {
        let uploads = files.inFlight.compactMap { files[$0]?.upload }
        for upload in uploads { upload.cancel() }
        await Self.wait(for: uploads)
    }

    /// The same, and begins no more except for a flush.
    func stop() async {
        isStopped = true
        await cancelAll()
    }

    /// If the task is cancelled, so are they.
    private static func wait(for uploads: [Task<Void, Never>]) async {
        await withTaskCancellationHandler {
            for upload in uploads { await upload.value }
        } onCancel: {
            for upload in uploads { upload.cancel() }
        }
    }

    // MARK: One file

    /// - Parameter isExtra: whether it isn't due (see `tryOne`).
    private func start(_ hash: ContentHash, isExtra: Bool = false) {
        if brake.isOn || isExtra { brake.tries.insert(hash) }
        let sent = FilesToUpload.SentBytes()
        files[hash]?.sent = sent
        files[hash]?.upload = Task {
            let result: Result<(outcome: Outcome, isSent: Bool), any Error>
            do {
                let done = try await upload(hash, sent)
                if done.outcome == .inBucket { try blobs.markAsInBucket(hash, true) }
                result = .success(done)
            } catch {
                result = .failure(error)
            }
            finish(hash, result, isExtra: isExtra)
            guard isExtra else { return }
            switch result {
            case .success((_, isSent: false)): tryOne()
            // One that was refused for its size stays the first that may be tried.
            case .failure(let error) where error is WaitsForWiFi && files[hash]?.isHeld == true: tryOne()
            default: break
            }
        }
    }

    private func finish(
        _ hash: ContentHash, _ result: Result<(outcome: Outcome, isSent: Bool), any Error>,
        isExtra: Bool
    ) {
        let wasTry = brake.tries.remove(hash) != nil
        let wasCut = cut.remove(hash) != nil
        guard var file = files[hash] else { return }
        defer {
            files[hash] = file
            settleRepair(of: hash)
        }
        let isSending = file.sent?.bytes != nil
        (file.upload, file.sent) = (nil, nil)
        switch result {
        case .success((let outcome, let isSent)):
            (file.outcome, file.failure, file.retry) = (outcome, nil, nil)
            (file.failuresInARow, file.isHeld) = (0, false)
            progress += 1
            if outcome == .inBucket { arrived.insert(hash) }
            // To find one there takes only the permission to read.
            if isSent {
                brake = Brake()
                if isExtra { retryNow(isBucketBack: true) }
            }
        case .failure(let error) where wasCut || error is WaitsForWiFi:
            // The repair looks for other files in its place.
            if file.isOfRepair { progress += 1 }
            if file.failure?.isAboutTheSize == true {
                // Wi-Fi wouldn't help it, so it doesn't count as waiting for that.
                file.isHeld = false
                file.retry = options.now() + Self.backoff(file.failures)
                file.firstRetry = file.retry
                file.failures += 1
                break
            }
            // It may have become free to go since it was cut short. What failed before says nothing of
            // why it waits now.
            if !wasCut { file.isHeld = true }
            (file.failure, file.failuresInARow, file.firstRetry) = (nil, 0, nil)
        case .failure(let error):
            // It was only stopped.
            if (try? rethrowCancellation(error)) == nil { return }
            let failure = failure(of: hash, error)
            if failure.description != file.failure?.description {
                progress += 1
            }
            let now = options.now()
            countOfFailures += 1
            (file.failure, file.lastFailure) = (failure, countOfFailures)
            file.failuresInARow += 1
            if isSending, file.isLarge, (error as? ObjectStoreError)?.mayHaveWritten == true {
                file.wasCutOff = true
            }
            if !isExtra {
                if failure.isTemporary {
                    brake.addFailure(of: hash, wasTry: wasTry, at: now, newest: newestChange)
                }
                file.retry = now + Self.backoff(file.failures)
                file.firstRetry = file.retry
                file.failures += 1
            }
        }
        onProgress()
    }

    /// 30 seconds, doubling up to an hour.
    private static func backoff(_ failuresBefore: Int) -> Duration {
        .seconds(min(30 * (1 << min(failuresBefore, 7)), 3_600))
    }

    private func upload(
        _ hash: ContentHash, _ sent: FilesToUpload.SentBytes
    ) async throws -> (outcome: Outcome, isSent: Bool) {
        let isListed = try await store.hasListedBlob(tag(hash))
        if isListed == true { return (.inBucket, false) }
        // A large one isn't sealed before the bucket has answered. Without a connection, each try
        // would write it to the disk again.
        if isListed == nil || size(of: hash) > Self.smallSize, try await remote.has(hash) {
            try await store.addUploadedBlob(tag(hash))
            return (.inBucket, false)
        }
        if try await mustWait(hash) { throw WaitsForWiFi() }
        // The bucket can have lost it. A failure mustn't keep it from being sent.
        try? blobs.markAsInBucket(hash, false)
        var remote = remote
        // Each attempt sends the whole file, also if only the answer was lost. The next try finds
        // that out first, with a HEAD.
        if size(of: hash) > Self.largeSize { remote.retries.attempts = 1 }
        sent.set(0)
        if try await remote.upload(hash, from: blobs, cache: options.cache, onSent: sent.set) {
            try await store.addUploadedBlob(tag(hash))
            return (.inBucket, true)
        }
        // Another device may have uploaded it since the listing.
        if isListed == false, try await remote.has(hash) {
            try await store.addUploadedBlob(tag(hash))
            return (.inBucket, false)
        }
        // If the user moved the graph, as when they put a backup in its place, the file is
        // with it, and the change must not go out as if nobody had the file.
        try await store.checkInPlace()
        return (.missing, false)
    }

    private func mustWait(_ hash: ContentHash) async throws -> Bool {
        if size(of: hash) <= options.largestUnaskedUpload { return false }
        let permission = try await store.sendingAnywhere()
        return files[hash].map { mustWait($0, permission) } ?? false
    }

    private func failure(of hash: ContentHash, _ error: any Error) -> Failure {
        if case GraphStoreError.fileSystem(let path, let code) = error,
            path.hasPrefix(blobs.root.path)
        {
            return Failure(
                description: "the file \(path) can't be read: \(systemReason(code)). "
                    + "The sync service tries it again by itself, at least once an hour. If it stays "
                    + "so, correct what keeps it from being read. "
                    + BlobDownloadError.deletingUnreadable,
                isTemporary: false)
        }
        // Every file is sealed there, so with a full disk, say, none can be. Each try gives the sealed
        // file another name, which would make the same failure look like a new one.
        var (error, isAboutTheCache) = (error, false)
        if case GraphStoreError.fileSystem(let path, let code) = error,
            path.hasPrefix(options.cache.path)
        {
            error = GraphStoreError.fileSystem(path: options.cache.path, errno: code)
            isAboutTheCache = true
        }
        let isAboutTheSize = (error as? ObjectStoreError)?.isAboutTheSize
        return Failure(
            description: "the file \(blobs.url(for: hash).path) can't be uploaded now: \(describe(error))",
            isTemporary: isAboutTheSize.map { !$0 } ?? isAboutTheCache,
            isAboutTheSize: isAboutTheSize ?? false)
    }
}
