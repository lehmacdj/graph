import Foundation
import GraphEncryption
import Testing
@testable import GraphSync

@Suite struct FilesToUploadTests {
    typealias File = FilesToUpload.File

    /// What the answers mean, found by a look at each file.
    struct Expected: Equatable {
        var next, nextSmall: ContentHash?
        var nextRetry: ContinuousClock.Instant?
        var inFlight, ofRepair, unneeded: Set<ContentHash>
        var failures: [ContentHash: Int64]

        init(_ all: [ContentHash: File], at now: ContinuousClock.Instant) {
            func those(_ condition: (File) -> Bool) -> Set<ContentHash> {
                Set(all.filter { condition($0.value) }.keys)
            }
            inFlight = those { $0.upload != nil }
            failures = all.filter { $0.value.failure != nil }.mapValues(\.first)
            nextRetry = all.values.filter(\.isWaiting).compactMap(\.retry).filter { $0 > now }.min()
            ofRepair = those(\.isOfRepair)
            unneeded = those { $0.outcome != nil && $0.changes.isEmpty }
            let hasLarge = inFlight.contains { all[$0]!.isLarge }
            let due = all.filter { _, file in
                file.isWaiting && file.retry.map { $0 <= now } ?? true && !(hasLarge && file.isLarge)
            }
            func first(_ kind: (File) -> Int) -> ContentHash? {
                due.min {
                    ($0.value.lastFailure, kind($0.value), $0.value.first, $0.key)
                        < ($1.value.lastFailure, kind($1.value), $1.value.first, $1.key)
                }?.key
            }
            next = first { _ in 0 }
            nextSmall = first { $0.isLarge ? 2 : $0.size > FileUploads.smallSize ? 1 : 0 }
        }

        init(_ files: inout FilesToUpload, at now: ContinuousClock.Instant) {
            next = files.next(at: now)
            nextSmall = files.next(at: now, isSmallFirst: true)
            nextRetry = files.nextRetry(after: now)
            failures = files.failures.mapValues(\.first)
            (inFlight, ofRepair, unneeded) = (files.inFlight, files.ofRepair, files.unneeded)
        }
    }

    static func hash(_ number: Int) -> ContentHash { ContentHash(of: Data("\(number)".utf8)) }

    /// Whatever happens to the files, the answers are those of a look at each of them.
    @Test(arguments: 1...20) func answers(seed: UInt64) {
        var random = SplitMix(state: seed)
        var files = FilesToUpload()
        var now = ContinuousClock.now
        var starts = 0
        for _ in 0..<1_500 {
            let hash = Self.hash(Int.random(in: 0..<40, using: &random))
            func at(_ range: Range<Int>) -> Int { Int.random(in: range, using: &random) }
            switch at(0..<13) {
            case 0...2:
                var file = files[hash] ?? File(
                    size: [10, 10, FileUploads.smallSize + 1, FileUploads.largeSize + 1][at(0..<4)],
                    first: .max)
                let change = Int64(at(0..<15))
                file.changes.insert(change)
                file.first = min(file.first, change)
                files[hash] = file
            case 3...5:
                if let next = files.next(at: now), files.inFlight.count < 4 {
                    files[next]?.upload = Task {}
                    starts += 1
                }
            case 6, 7:
                guard let hash = files.inFlight.min(), var file = files[hash] else { continue }
                file.upload = nil
                switch at(0..<4) {
                case 0: break  // it was only stopped
                case 1:
                    file.failure = .init(description: "", isTemporary: at(0..<2) == 0)
                    file.failures += 1
                    file.lastFailure = starts
                    file.retry = now + .seconds(at(0..<40))
                default: (file.outcome, file.failure, file.retry) = (.inBucket, nil, nil)
                }
                files[hash] = file
            case 8: files[hash]?.isOfRepair.toggle()
            case 9: if files[hash]?.upload == nil { files[hash] = nil }
            case 10:
                files[hash]?.outcome = nil
                files[hash]?.changes = []
            case 11:
                // A flush doesn't wait for the time of a file.
                if files[hash]?.isWaiting == true { files[hash]?.upload = Task {} }
            default:
                now += .seconds(at(0..<20))
                if at(0..<4) == 0 {
                    for hash in files.all.keys {
                        files[hash]?.failures = 0
                        files[hash]?.retry = nil
                    }
                }
            }
            let expected = Expected(files.all, at: now)
            // Asked alone, since `next` also takes those that are due.
            var copy = files
            #expect(copy.nextRetry(after: now) == expected.nextRetry)
            #expect(Expected(&files, at: now) == expected)
        }
        #expect(starts > 50)
    }

    /// The work for each file doesn't grow with their number.
    @Test func looksAtFewFiles() {
        var files = FilesToUpload()
        let count = 5_000
        for number in 0..<count {
            files[Self.hash(number)] = File(
                size: 10, changes: [Int64(number)], first: Int64(number))
        }
        for number in 0..<count {
            #expect(files.next(at: .now) == Self.hash(number))
            files[Self.hash(number)]?.upload = Task {}
            files[Self.hash(number)]?.upload = nil
            files[Self.hash(number)]?.outcome = .inBucket
        }
        #expect(files.next(at: .now) == nil)
        #expect(files.looks <= 3 * count)
    }

    /// Nor if all of them fail again and again, as without a network.
    @Test func looksAtFewFilesThatFail() {
        var files = FilesToUpload()
        let count = 2_000, rounds = 4
        for number in 0..<count {
            files[Self.hash(number)] = File(
                size: 10, changes: [Int64(number)], first: Int64(number))
        }
        var now = ContinuousClock.now
        for round in 1...rounds {
            for number in 0..<count {
                #expect(files.next(at: now) == Self.hash(number))
                files[Self.hash(number)]?.upload = Task {}
                var file = files[Self.hash(number)]!
                file.upload = nil
                file.failure = .init(description: "", isTemporary: true)
                (file.failures, file.retry) = (round, now + .seconds(30))
                files[Self.hash(number)] = file
                #expect(files.nextRetry(after: now) == now + .seconds(30))
            }
            #expect(files.next(at: now) == nil)
            now += .seconds(30)
        }
        #expect(files.looks <= 6 * count * rounds)
    }

    private struct SplitMix: RandomNumberGenerator {
        var state: UInt64
        mutating func next() -> UInt64 {
            state &+= 0x9E37_79B9_7F4A_7C15
            var z = state
            z = (z ^ (z >> 30)) &* 0xBF58_476D_1CE4_E5B9
            z = (z ^ (z >> 27)) &* 0x94D0_49BB_1331_11EB
            return z ^ (z >> 31)
        }
    }
}
