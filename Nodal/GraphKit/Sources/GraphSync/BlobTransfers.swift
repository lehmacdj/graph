import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

extension RemoteGraph {
    func has(_ blob: ContentHash) async throws -> Bool {
        try await store.head(key(.blob(keys.blobTag(blob)))) != nil
    }

    /// Uploads a blob, whatever is there under its name.
    /// - Returns: false if there is no intact file of it here. That includes one
    ///   that changes again and again while it is sealed.
    /// - Parameter isIntact: for tests, which change the file right after it.
    /// - Parameter onSent: called with the number of bytes that have been sent.
    func upload(
        _ blob: ContentHash, from blobs: ContentStore, cache: URL,
        isIntact: (@Sendable (ContentHash) throws -> Bool)? = nil,
        onSent: @escaping @Sendable (Int64) -> Void = { _ in }
    ) async throws -> Bool {
        let isIntact = isIntact ?? blobs.isIntact
        for _ in 1...2 {
            guard try isIntact(blob) else { return false }
            do {
                try await putSealed(
                    blobs.url(for: blob), as: .blob(keys.blobTag(blob)), cache: cache,
                    onSent: onSent)
                return true
            } catch SealingError.contentChanged {
                // Whether that is damage is for another look at the file to say.
            }
        }
        return false
    }

    /// Seals a file into another, and uploads that.
    func putSealed(
        _ file: URL, as name: ObjectName, cache: URL,
        onSent: @escaping @Sendable (Int64) -> Void = { _ in }
    ) async throws {
        let sealed = cache.appending(path: "sealed-\(UUID().uuidString)")
        defer { unlink(sealed.path) }
        try seal(file, to: sealed, as: name)
        try await put(.file(sealed), as: name, onSent: onSent)
    }

    private func seal(_ file: URL, to sealed: URL, as name: ObjectName) throws {
        let input = try LocalFile(file.path, O_RDONLY)
        let output = try LocalFile(sealed.path, O_WRONLY | O_CREAT | O_EXCL)
        var sealer = try EnvelopeSealer(
            name: name, contentLength: try input.size(), keys: keys, read: input.read(upTo:))
        while let piece = try sealer.next() {
            try Task.checkCancellation()
            try output.write(piece)
        }
    }

    /// Writes an object whose name holds one plaintext, so it may be sent again
    /// when it isn't clear whether it arrived.
    func put(
        _ content: ObjectContent, as name: ObjectName,
        onSent: @escaping @Sendable (Int64) -> Void = { _ in }
    ) async throws {
        var attempt = 0
        while true {
            do {
                try await store.put(key(name), content) { [onProgress] in
                    onProgress()
                    onSent($0)
                }
                return
            } catch let error as ObjectStoreError where error.mayHaveWritten {
                attempt += 1
                guard attempt < retries.attempts else { throw error }
                onSent(0)
                try await retries.pause(attempt)
            }
        }
    }
}

/// Files in their order, of which any can be taken out. There can be very many, so nothing here walks
/// through them.
struct WaitingFiles<Hash: Hashable> {
    /// The first one last, with those that were taken out.
    private var order: [Hash] = []
    private var left: Set<Hash> = []

    init(_ hashes: [Hash] = []) { (order, left) = (hashes.reversed(), Set(hashes)) }

    var count: Int { left.count }
    var isEmpty: Bool { left.isEmpty }

    mutating func remove(_ hash: Hash) { left.remove(hash) }

    mutating func popFirst() -> Hash? {
        while let hash = order.popLast() {
            if left.remove(hash) != nil { return hash }
        }
        return nil
    }
}

/// Downloads the blobs that this device should have (docs/storage-sync/blobs.md, Wants and
/// pins, and Fetching). It runs beside discovery and the uploads of changes, which never wait
/// for it.
public actor BlobTransfers {
    private let remote: RemoteGraph
    private let store: LogStore
    private let cache: URL
    private let requestsInFlight: Int
    private let now: @Sendable () -> ContinuousClock.Instant
    private let sleep: @Sendable (Duration) async throws -> Void
    /// When to try again what failed. Kept only in memory, so a restart tries
    /// everything at once.
    private var retries: [ContentHash: ContinuousClock.Instant] = [:]
    /// How often the bucket has answered: with a file or a part of one, or a whole discovery.
    private var answers = 0
    /// The files whose last request ended without an answer. If the connection is lost, that
    /// happens to every file that is under way, so it counts against a file only if it happens
    /// again after an answer to something. The file is asked for again as soon as there is one,
    /// and before that only if a client waits.
    private var unanswered: [ContentHash: Unanswered] = [:]
    /// Since a file was stored, without those that are about one file, such as one that the
    /// bucket lacks. When there are `Discovery.failuresInARow`, no pinned file is asked for until
    /// `goOn`.
    private var failuresInARow = 0
    /// The pinned files that didn't come since a file was stored, and those that don't fit.
    private var failures: [ContentHash: any Error] = [:]
    /// Why each wanted file didn't come when it was asked for last.
    private var lastErrors: [ContentHash: any Error] = [:]
    /// Set while no pinned file is asked for because of the disk.
    private var lacksSpace: LacksSpace?
    /// Why pinned files don't come, for the graph's status, as nobody waits for one of them.
    private(set) var problem: (any Error)?
    private let problemBeganOrEnded: @Sendable () -> Void
    /// What is under way.
    private(set) var activity: EngineActivity.Files?
    private let filesBegan: @Sendable () -> Void
    private var pinned: PinnedFiles {
        didSet { pinnedFiles[store] = pinned }
    }
    private let pinnedFiles: PinnedFilesMemory
    /// See `EngineOptions.conditions`.
    private var conditions: DeviceConditions

    /// - Parameter requestsInFlight: how many requests are made at once, or twice as many while
    ///   clients ask for files.
    /// - Parameter sleep: for tests. An engine whose waits pass at once doesn't hand on its own:
    ///   files that go on failing would keep each other's pass from ending.
    /// - Parameter problem: what the engine before this one said. It stands until a file is
    ///   stored, or all have been tried.
    /// - Parameter conditions: see `conditionsChanged`.
    public init(
        remote: RemoteGraph, store: LogStore, cache: URL,
        requestsInFlight: Int = RemoteGraph.fetchesInFlight,
        now: @escaping @Sendable () -> ContinuousClock.Instant = { .now },
        sleep: @escaping @Sendable (Duration) async throws -> Void = {
            try await Task.sleep(for: $0)
        },
        pinnedFiles: PinnedFilesMemory = PinnedFilesMemory(),
        conditions: DeviceConditions = DeviceConditions(isMetered: false), problem: (any Error)? = nil,
        problemBeganOrEnded: @escaping @Sendable () -> Void = {},
        filesBegan: @escaping @Sendable () -> Void = {}
    ) {
        self.remote = remote
        self.store = store
        self.cache = cache
        self.requestsInFlight = requestsInFlight
        (self.now, self.sleep) = (now, sleep)
        (self.pinnedFiles, pinned) = (pinnedFiles, pinnedFiles[store])
        (self.problem, self.problemBeganOrEnded) = (problem, problemBeganOrEnded)
        (self.filesBegan, self.conditions) = (filesBegan, conditions)
    }

    /// The pinned files wait while these hold them, unless the user lets them load anywhere. The next
    /// `serveWants` goes on with them. One that runs stops before its next request for one.
    func conditionsChanged(_ conditions: DeviceConditions) { self.conditions = conditions }

    private func holdsPinnedFiles() async throws -> Bool {
        if !conditions.holdPinnedFiles { return false }
        return try await store.loadingAnywhere() == nil
    }

    /// How many files wait for a connection that isn't metered, and how many for power: the same ones
    /// if both is in their way. Nil if none does.
    var waiting: (forWiFi: Int?, forPower: Int?) {
        get async throws {
            let (isMetered, savesPower) = (conditions.isMetered, conditions.savesPower)
            guard isMetered == true || isMetered != nil && savesPower, try await holdsPinnedFiles(),
                try await !store.syncState().isRetired
            else { return (nil, nil) }
            let count = try await store.pinnedFilesToDownload()
            if count == 0 { return (nil, nil) }
            return (isMetered == true ? count : nil, savesPower ? count : nil)
        }
    }

    /// Once the files may load again, what failed is tried at once, unless it is of no use in the
    /// bucket.
    private func forgetFailures() async throws {
        let ofClients = Set(try await store.wants(ofClients: true).map(\.hash))
        retries = retries.filter {
            lastErrors[$0.key] is BlobDownloadError || ofClients.contains($0.key)
        }
        unanswered = unanswered.filter { ofClients.contains($0.key) }
        (failures, failuresInARow, lacksSpace) = ([:], 0, nil)
    }

    /// Ends the user's permission if all that it can bring is here, as it would hold for later files
    /// too. Only a file whose error can pass by itself keeps it.
    /// - Parameter permission: from before anything was asked for. A later one stays.
    private func endLoadingAnywhere(_ permission: Int64, isFull: Bool) async throws {
        if !isFull {
            pinned = try await store.pinArrivals(since: pinned)
            // A new device doesn't know all of them before it has read the history.
            guard try await store.historyProgress() == nil,
                try await !store.wants().contains(where: {
                    isDue($0) || (lastErrors[$0.hash] as? ObjectStoreError)?.mayHaveWritten == true
                })
            else { return }
        }
        try await store.endLoadingAnywhere(permission)
    }

    /// When the first of the pinned files that didn't come is asked for again. Nil if that waits for
    /// `goOn`.
    var nextRetry: ContinuousClock.Instant? {
        failuresInARow >= Discovery.failuresInARow
            ? nil : failures.keys.compactMap { retries[$0] }.min()
    }

    /// The bucket has answered a discovery. The next `serveWants` asks for pinned files again.
    /// One that runs may go on for hours if every request for a file waits for its timeout, so
    /// what has failed is said here too.
    func goOn() {
        failuresInARow = 0
        answers += 1
        if !failures.isEmpty { sayWhatFailed() }
    }

    private func sayWhatFailed() {
        let failure = failures.values.first
        say(lacksSpace ?? (failure is LacksSpace ? failure : failure.map(DownloadFailure.init)))
    }

    /// Nil if so many bytes fit on the disk besides what stays free.
    private func lackOfSpace(for size: Int64, file: Int64? = nil) -> LacksSpace? {
        guard let free = store.freeSpace(), free - LogStore.spaceLeftFree < size else { return nil }
        return LacksSpace(file: file, free: free)
    }

    private func say(_ problem: (any Error)?) {
        let isNews = (problem == nil) != (self.problem == nil)
        self.problem = problem
        if isNews { problemBeganOrEnded() }
    }

    /// How many large files are downloaded at once, of the pinned ones and of the clients' each.
    /// Small ones pass them.
    static let largeFilesInFlight = 2
    /// How many files at most wait until those before them are stored.
    static let mostWaiting = 64
    /// How many seconds a file for which a client waits isn't asked for again if the bucket can't
    /// be reached: doubling from the first to the last.
    static let unreachableTimes = 5...60

    private struct Unanswered {
        /// What `answers` was then.
        var answers: Int
        /// How many in a row haven't counted since a client asked last. 0 if the last one has.
        var uncounted: Int
    }

    private enum Event: Sendable {
        case answered(Download, (any Error)?)
        case stored([ContentHash], failures: [ContentHash: any Error], isAlone: Bool)
        /// The database has changed, so clients may want something else.
        case changed
        /// A client's file that failed may be due at this time.
        case due(ContinuousClock.Instant)
    }

    /// Downloads what is wanted, several files at once, and stores together what has arrived.
    /// What clients ask for goes first: while one of their files is under way, no request for a
    /// pinned file begins, and theirs are stored without waiting for others.
    /// - Returns: when to call this again because of blobs that failed.
    public func serveWants() async throws -> ContinuousClock.Instant? {
        let changes = await store.changes()
        defer { activity = nil }
        let permission = try await store.loadingAnywhere()
        try await store.freeDownloads()
        for (hash, error) in failures {
            if let size = (error as? LacksSpace)?.file, lackOfSpace(for: size) == nil {
                retries[hash] = nil
            }
        }
        return try await withThrowingTaskGroup(of: Event.self) { group in
            // What is wanted and isn't under way, the first one last. There can be very many
            // pinned ones, so they aren't all read again after each download.
            var asked: [BlobWant] = []
            var waiting = WaitingFiles<ContentHash>()
            // When the first of the clients' files that failed is due, if nothing is answered before.
            var nextAsked: ContinuousClock.Instant?
            // For which of these times there is an alarm. Those for others still ring.
            var alarm: ContinuousClock.Instant?
            // Until a file is stored or has failed.
            var underWay: Set<ContentHash> = []
            // Those of them for which a client waits.
            var ofClients: Set<ContentHash> = []
            var requested: Set<ContentHash> = []
            // Large files between two requests, first those that are begun: a part of them was
            // asked for.
            var large: [Download] = []
            var begun: Set<ContentHash> = []
            var arrived: [Download] = []
            var (isStoring, isListening, hasChanged) = (false, false, true)
            var version: [Int64] = []
            // Until the next call, which each cycle of the engine brings.
            var isFull = false
            // What `holdsPinnedFiles` said last.
            var isHeld = false
            // For `activity`.
            var countOfStored = 0
            var sizes: [ContentHash: EngineActivity.Size] = [:]

            func request(_ download: Download) {
                requested.insert(download.hash)
                let isWaitedFor = ofClients.contains(download.hash)
                group.addTask { [remote, store] in
                    var download = download
                    do {
                        try await download.request(
                            from: remote, into: store.blobs, isWaitedFor: isWaitedFor)
                        return .answered(download, nil)
                    } catch {
                        return .answered(download, download.explained(error))
                    }
                }
            }
            func holds() async throws -> Bool {
                isHeld = try await holdsPinnedFiles()
                return isHeld
            }
            func requestLarge(isOfClient: Bool) -> Bool {
                let isMeant = { ofClients.contains($0) == isOfClient }
                let isFull = begun.count(where: isMeant) >= Self.largeFilesInFlight
                guard let i = large.firstIndex(where: {
                    isMeant($0.hash) && (!isFull || begun.contains($0.hash))
                }) else { return false }
                begun.insert(large[i].hash)
                request(large.remove(at: i))
                return true
            }
            func keep(_ downloads: [Download], isAlone: Bool) {
                group.addTask { [store] in
                    var failures = store.blobs.store(downloads.map { ($0.hash, $0.writer) })
                    for download in downloads {
                        guard let error = failures[download.hash] else { continue }
                        failures[download.hash] = download.explained(error)
                        store.blobs.deleteDownloads(of: download.hash)
                    }
                    let hashes = downloads.map(\.hash)
                    let stored = hashes.filter { failures[$0] == nil }
                    if !stored.isEmpty { try await store.fulfil(stored) }
                    return .stored(hashes, failures: failures, isAlone: isAlone)
                }
            }
            /// Before the first part, also of a download that goes on, all that is expected has to
            /// fit, and then only the rest of this file, since others can wait.
            func lack(for download: Download) -> LacksSpace? {
                guard let size = download.progress else { return nil }
                let isNew = size.done == 0 || !begun.contains(download.hash)
                return lackOfSpace(
                    for: (isNew ? Array(sizes.values) : [size]).reduce(0) { $0 + $1.all - $1.done },
                    file: size.all)
            }
            func end(_ hash: ContentHash) {
                underWay.remove(hash)
                ofClients.remove(hash)
                begun.remove(hash)
                sizes[hash] = nil
            }

            while true {
                try Task.checkCancellation()
                if !isListening {
                    isListening = true
                    group.addTask {
                        for await _ in changes { break }
                        return .changed
                    }
                }
                if hasChanged || nextAsked.map({ $0 <= now() }) == true {
                    hasChanged = false
                    version = try await store.versionOfClientWants()
                    let wants = try await store.wants(ofClients: true)
                        .filter { !ofClients.contains($0.hash) }
                    asked = wants.filter(isDue).reversed()
                    nextAsked = wants.filter { !isDue($0) }.compactMap { retries[$0.hash] }.min()
                    // They count once.
                    for want in asked { waiting.remove(want.hash) }
                }
                while ofClients.intersection(requested).count < requestsInFlight,
                    let hash = asked.popLast()?.hash
                {
                    ofClients.insert(hash)
                    if underWay.insert(hash).inserted {
                        request(Download(hash))
                    } else if let i = arrived.firstIndex(where: { $0.hash == hash }) {
                        keep([arrived.remove(at: i)], isAlone: true)
                    }
                }
                while requestLarge(isOfClient: true) {}
                // The conditions can change after each request.
                while try await !holds(), ofClients.isEmpty, requested.count < requestsInFlight, !isFull,
                    arrived.count < Self.mostWaiting, failuresInARow < Discovery.failuresInARow
                {
                    if requestLarge(isOfClient: false) { continue }
                    let next = try await nextWanted(&waiting, except: underWay)
                    lacksSpace = next == nil ? nil : lackOfSpace(for: 0)
                    guard let next, lacksSpace == nil else {
                        isFull = next != nil
                        if isFull { sayWhatFailed() }
                        break
                    }
                    underWay.insert(next)
                    request(Download(next))
                }
                if isHeld { waiting = WaitingFiles() }
                if !arrived.isEmpty, !isStoring {
                    isStoring = true
                    keep(arrived, isAlone: false)
                    arrived = []
                }
                if underWay.count == large.count {
                    group.cancelAll()
                    if isHeld {
                        try await forgetFailures()
                        if conditions.isMetered != nil {
                            say(nil)
                            pinned = try await store.pinArrivals(since: pinned)
                        }
                        return nextAsked
                    }
                    let isCutOff = isFull || failuresInARow >= Discovery.failuresInARow
                    // If only clients' files were tried, what was said of the pinned ones stands.
                    if !failures.isEmpty || !isCutOff { sayWhatFailed() }
                    if let permission, isFull || !isCutOff {
                        try await endLoadingAnywhere(permission, isFull: isFull)
                    }
                    // Without `goOn`, pinned files don't become due.
                    return isCutOff ? nextAsked : retries.values.min()
                }

                // What is under way can take minutes.
                if let nextAsked, alarm != nextAsked {
                    alarm = nextAsked
                    group.addTask { [sleep, now] in
                        try await sleep(max(.zero, nextAsked - now()))
                        return .due(nextAsked)
                    }
                }
                let isFirst = activity == nil
                activity = EngineActivity.Files(
                    done: countOfStored,
                    all: countOfStored + underWay.count + waiting.count
                        + asked.count { !underWay.contains($0.hash) },
                    large: begun.sorted().compactMap { hash in
                        sizes[hash].map { .init(hash: hash.hex, size: $0) }
                    })
                if isFirst { filesBegan() }
                switch try await group.next()! {
                case .changed:
                    isListening = false
                    // Each file that is stored changes the database too.
                    if try await store.versionOfClientWants() != version { hasChanged = true }
                case .due(let time): if alarm == time { alarm = nil }
                case .answered(let download, let error?):
                    requested.remove(download.hash)
                    end(download.hash)
                    try await fail(download.hash, error)
                    hasChanged = true
                case .answered(let download, nil):
                    let hash = download.hash
                    requested.remove(hash)
                    sizes[hash] = download.progress
                    if download.wasAnswered {
                        answers += 1
                        if nextAsked != nil { hasChanged = true }
                    }
                    if download.hasArrived {
                        begun.remove(hash)
                        if ofClients.contains(hash) {
                            keep([download], isAlone: true)
                        } else {
                            arrived.append(download)
                        }
                    } else if !download.isLarge {
                        // It begins again.
                        if !ofClients.contains(hash), try await holdsPinnedFiles() {
                            end(hash)
                        } else {
                            request(download)
                        }
                    } else if !ofClients.contains(hash), let error = lack(for: download) {
                        end(hash)
                        store.blobs.deleteDownloads(of: hash)
                        try await fail(hash, error)
                    } else {
                        large.insert(download, at: begun.contains(hash) ? 0 : large.count)
                    }
                case .stored(let hashes, let failures, let isAlone):
                    if !isAlone { isStoring = false }
                    for hash in hashes {
                        end(hash)
                        if let error = failures[hash] {
                            try await fail(hash, error)
                            hasChanged = true
                        } else {
                            (retries[hash], unanswered[hash]) = (nil, nil)
                            failuresInARow = 0
                            self.failures = self.failures.filter {
                                $0.key != hash && $0.value is LacksSpace
                            }
                            sayWhatFailed()
                            countOfStored += 1
                        }
                    }
                }
            }
        }
    }

    /// The next pinned file that isn't under way.
    private func nextWanted(
        _ waiting: inout WaitingFiles<ContentHash>, except underWay: Set<ContentHash>
    ) async throws -> ContentHash? {
        while true {
            if waiting.isEmpty {
                pinned = try await store.pinArrivals(since: pinned)
                let wants = try await store.wants()
                let hashes = Set(wants.map(\.hash))
                retries = retries.filter { hashes.contains($0.key) }
                unanswered = unanswered.filter { hashes.contains($0.key) }
                failures = failures.filter { hashes.contains($0.key) }
                lastErrors = lastErrors.filter { hashes.contains($0.key) }
                waiting = WaitingFiles(
                    wants.filter { isDue($0) && !underWay.contains($0.hash) }.map(\.hash))
            }
            guard let hash = waiting.popFirst() else { return nil }
            // Nobody may want it any more, or a client has got it meanwhile, or was told an error.
            if !underWay.contains(hash), let want = try await store.want(for: hash), isDue(want) {
                return hash
            }
        }
    }

    private func isDue(_ want: BlobWant) -> Bool {
        let last = unanswered[want.hash]
        if let last, last.uncounted > 0, last.answers != answers { return true }
        guard let time = retries[want.hash] else {
            return last == nil || want.reasons.contains(.client)
        }
        // A client that asks again after an error has taken that away.
        return want.error == nil || time <= now()
    }

    private func fail(_ hash: ContentHash, _ error: any Error) async throws {
        // Nobody is to be told of a download that was only stopped.
        try rethrowCancellation(error)
        let want = try await store.want(for: hash)
        let isWaitedFor = want?.reasons.contains(.client) == true
        lastErrors[hash] = error
        if !(error is BlobDownloadError) {
            failuresInARow += 1
            if !isWaitedFor { failures[hash] = error }
        } else {
            // The bucket has answered, and the want says what.
            failures[hash] = nil
        }
        var uncounted = 0
        if (error as? ObjectStoreError)?.isUnreachable == true {
            let last = unanswered[hash]
            if last == nil || last?.answers == answers {
                uncounted = 1 + (want?.error == nil ? 0 : last?.uncounted ?? 0)
            }
            unanswered[hash] = Unanswered(answers: answers, uncounted: uncounted)
        } else {
            unanswered[hash] = nil
        }
        let counts = uncounted == 0
        guard counts || isWaitedFor else {
            retries[hash] = nil
            return
        }
        // 30 seconds, doubling up to an hour, after the first failure that counts.
        let attempts = (want?.attempts ?? 0) + (counts ? 1 : 0)
        let backoff = attempts == 0 ? 0 : min(30 << min(attempts - 1, 7), 3_600)
        let times = Self.unreachableTimes
        let pause = counts ? 0 : min(times.lowerBound << min(uncounted - 1, 7), times.upperBound)
        retries[hash] = now() + .seconds(max(backoff, pause))
        if counts || want?.error != describe(error) {
            let isMissing = error as? BlobDownloadError == .notInRemote
            try await store.recordFailure(
                of: hash, describe(error), isMissing: isMissing,
                isUnusable: error is BlobDownloadError && !isMissing, isAttempt: counts)
        }
    }
}

/// A file on its way here, by one request after the other.
private struct Download: Sendable {
    /// One request brings a file whose object isn't larger. A large one comes in parts.
    static let smallSize: Int64 = 1_024 * 1_024

    let hash: ContentHash
    private(set) var hasArrived = false
    /// Whether the last request brought something from the bucket.
    private(set) var wasAnswered = false
    /// Nil also when it has arrived, if an intact file was here.
    private(set) var writer: ContentStore.Writer?
    private var parts: ObjectParts?
    /// The file here, if it can't be read, and why. It stays until a whole one takes its place.
    private var unreadable: (path: String, reason: String)?
    /// Whether all of it was here once, with other content, as the name of its file says too.
    private var isAnew = false
    /// Whether the object was junk once for another reason.
    private var isSecondTry = false
    /// How often another envelope has taken the object's place.
    private var replacements = 0

    init(_ hash: ContentHash) { self.hash = hash }

    var isLarge: Bool { parts != nil }
    var progress: EngineActivity.Size? { parts?.progress }

    /// Makes the next request, and writes what it brings.
    /// - Parameter isWaitedFor: whether somebody is to know at once that the bucket can't be
    ///   reached. Otherwise a file is asked for again for some seconds.
    @concurrent mutating func request(
        from remote: RemoteGraph, into blobs: ContentStore, isWaitedFor: Bool
    ) async throws {
        wasAnswered = false
        do {
            if parts == nil {
                try await begin(remote, blobs, isWaitedFor: isWaitedFor)
            } else {
                try await readNextPart(remote, blobs)
            }
            // Here, so that the files of one group are handed to the drive side by side.
            if hasArrived { try writer?.sync() }
        } catch let junk as JunkObject {
            // Whether a chunk opens doesn't depend on what is here, so that stays: it ends before
            // the part with that chunk.
            let isContentWrong = junk == .contentDoesNotMatchName
            guard !(isContentWrong ? isAnew : isSecondTry) else {
                blobs.deleteDownloads(of: hash)
                throw BlobDownloadError.damaged(
                    object: remote.key(.blob(remote.keys.blobTag(hash))), reason: junk.reason)
            }
            if isContentWrong {
                isAnew = true
                try writer?.beginAnew()
            } else {
                // It may have been damaged on the way.
                isSecondTry = true
            }
            parts = nil
            try await remote.retries.pause(1)
        } catch where error is BlobDownloadError || writer != nil && error is GraphStoreError {
            blobs.deleteDownloads(of: hash)
            throw error
        }
    }

    /// If the file here can't be read, and no other can take its place, says both.
    func explained(_ error: any Error) -> any Error {
        guard let unreadable else { return error }
        var problem = describe(error)
        if case GraphStoreError.fileSystem(unreadable.path, _) = error {
            problem = "No other copy can be stored here: \(problem). Check that its folder can be written"
        } else if !(error is BlobDownloadError) {
            return error
        }
        return BlobDownloadError.unreadable(
            path: unreadable.path, reason: unreadable.reason, remote: problem)
    }

    private mutating func begin(
        _ remote: RemoteGraph, _ blobs: ContentStore, isWaitedFor: Bool
    ) async throws {
        do {
            if try blobs.isIntact(hash) {
                hasArrived = true
                return
            }
        } catch GraphStoreError.fileSystem(let path, let code) {
            unreadable = (path, systemReason(code))
        }
        // First, so that nothing is downloaded that can't be stored.
        try blobs.checkFolder(of: hash)
        let file = try blobs.writer(isDownload: true)
        let name = ObjectName.blob(remote.keys.blobTag(hash))
        let key = remote.key(name)
        let get = { try await remote.store.get(key, unless: nil, limit: Self.smallSize) }
        let answer = try await isWaitedFor ? get() : remote.repeating(get)
        wasAnswered = true
        switch answer {
        case .absent, .unchanged: throw BlobDownloadError.notInRemote
        case .object(let object):
            // The name of the object is made from the content's hash, and is checked.
            let content = try remote.keys.open(object.data, as: name)
            try file.write(content)
            writer = file
            hasArrived = true
        case .tooLarge(let info):
            parts = try ObjectParts(
                name, of: info, partSize: RemoteGraph.partSize, keys: remote.keys)
            if let kept = blobs.keptDownload(of: hash) {
                parts!.kept = min(kept.length, Int(info.size))
                if kept.isAnew { isAnew = true }
            }
        }
    }

    private mutating func readNextPart(_ remote: RemoteGraph, _ blobs: ContentStore) async throws {
        // Not before, as any number of large files can wait for their first part.
        let writer = try self.writer ?? blobs.writer(for: hash, isAnew: isAnew)
        self.writer = writer
        let place = parts!.opener.contentOpened
        let answer = try await parts!.readNext(from: remote) { try writer.write($0, at: place) }
        wasAnswered = true
        switch answer {
        case .read:
            let opener = parts!.opener
            // Only now, so that the length counts no chunk that isn't open and checked.
            try writer.setLength(parts!.isComplete ? opener.contentLength : opener.opened)
            if !parts!.isComplete { return }
            // What is in the file decides, whoever wrote it.
            guard try writer.holds(hash, length: opener.contentLength) else {
                throw JunkObject.contentDoesNotMatchName
            }
            hasArrived = true
        case .absent: throw BlobDownloadError.notInRemote
        case .changed:
            // It was uploaded again, in another envelope. What is here still fits: it is opened,
            // and the same content has the same chunks.
            replacements += 1
            guard replacements < remote.retries.attempts else {
                throw ObjectStoreError.replacedDuringDownload(
                    remote.key(.blob(remote.keys.blobTag(hash))))
            }
            parts = nil
            try await remote.retries.pause(replacements)
        }
    }
}

/// Pinned files don't come.
struct DownloadFailure: Error, CustomStringConvertible {
    var description: String

    init(_ error: any Error) {
        description = "Couldn't download a file that this device keeps: \(describe(error))"
    }
}

/// The disk has no room for files that no program waits for.
struct LacksSpace: Error, CustomStringConvertible {
    private static let end = "Free some space, and the download goes on by itself, or turn off "
        + "ge sync all-files. Files that you open are downloaded all the same (not-enough-space)"

    /// The size of the one that doesn't fit. Nil if none does.
    var file: Int64?
    var free: Int64

    var description: String {
        (file.map { "A file of \(LogStoreError.size($0)) isn't" } ?? "Not all files are")
            + " downloaded, since the disk has only \(LogStoreError.size(free)) free, and "
            + "\(LogStoreError.size(LogStore.spaceLeftFree)) of it is left alone. \(Self.end)"
    }

    static func isOne(_ error: String) -> Bool { error.hasSuffix(end) }
}

/// Why a wanted blob can't be downloaded.
public enum BlobDownloadError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case notInRemote
    case damaged(object: String, reason: String)
    /// - Parameter remote: why no other can take its place.
    case unreadable(path: String, reason: String, remote: String)

    public var description: String {
        switch self {
        case .notInRemote:
            return "The bucket doesn't have the data. A device that has it can upload it with "
                + "ge sync repair (blob-not-in-remote)"
        case .damaged(let object, let reason):
            // The object may be all that is left of the file, or only the downloads here are damaged.
            return "The stored copy, \(object), can't be used: \(reason). If the file still opens on "
                + "another device, delete the object in the bucket, then run `ge sync repair` on that "
                + "device. Otherwise delete nothing (blob-damaged)"
        case .unreadable(let path, let reason, let remote):
            return "\(remote). The file here, \(path), can't be read: \(reason). Correct that. "
                + Self.deletingUnreadable
        }
    }

    /// The end of each text about a file here that can't be read.
    static let deletingUnreadable = "Don't delete the file: it may be the only copy. If you do, its "
        + "content can be lost, and changes that aren't sent yet sync without it (unreadable-blob)"

    public var errorDescription: String? { description }
}
