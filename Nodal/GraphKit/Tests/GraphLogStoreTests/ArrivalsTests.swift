import Foundation
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore

@Suite struct ArrivalsTests {
    /// Whoever has read the log looks only at what came since, and at those that were only named.
    @Test func readNothingAgain() async throws {
        let scratch = try Scratch()
        let store = try scratch.store("g", mode: .synced)
        func change(_ n: Int, previous: ChangeID? = nil) throws -> Data {
            try operation(
                counter: UInt32(n), previous: previous, [.addNode(node(n), created: nil)])
        }
        let late = try change(1)
        try await store.receive([change(2, previous: id(late))], at: 2)
        func look() async throws -> (steps: Int, mark: LogMark) {
            let (_, mark) = try await store.arrivals(since: LogMark())
            #expect(mark.named.count == 1)
            let before = await store.stepsRun()
            let (spans, now) = try await store.arrivals(since: mark)
            #expect(spans == [] && now == mark)
            return (await store.stepsRun() - before, mark)
        }
        let few = try await look().steps
        try await store.receive((3...300).map { try change($0) }, at: 3)
        let (steps, mark) = try await look()
        #expect(steps == few)

        // The late one comes, and another that names one that isn't here.
        let absent = try change(301)
        try await store.receive([late])
        try await store.receive([change(302, previous: id(absent))], at: 302)
        let (spans, now) = try await store.arrivals(since: mark)
        let number = try #require(mark.named.first)
        #expect(spans == [
            .init(last: number - 1, newest: number), .init(last: mark.newest, newest: now.newest),
        ])
        #expect(
            try await store.column("SELECT n FROM change WHERE state = 0")
                == now.named.map { .integer($0) })
        #expect(now.named.count == 1)
    }
}

extension LogStore {
    fileprivate func stepsRun() -> Int { db.stepsRun }
}
