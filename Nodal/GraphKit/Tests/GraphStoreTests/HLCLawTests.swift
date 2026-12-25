import GraphStore
import Testing

@Suite struct HLCLawTests {
    @Test func localEventsStrictlyIncrease() throws {
        var rng = SplitMix64(seed: 7)
        var clock = HLC.zero
        for _ in 0..<10_000 {
            let now = Int64(rng.next() % 1000)
            let next = try #require(clock.localEvent(now: now))
            #expect(next > clock)
            #expect(next.wall >= now)
            clock = next
        }
    }

    @Test func receiveDominatesWhatIsNearAndStaysNearNow() {
        var rng = SplitMix64(seed: 11)
        for _ in 0..<10_000 {
            let now = 1_000_000 + Int64(rng.next() % 1_000_000)
            let local = HLC(wall: now - 500_000 + Int64(rng.next() % 1_000_000),
                            counter: UInt32(rng.next() % 3))
            let remote = HLC(wall: now - 500_000 + Int64(rng.next() % 600_000),
                             counter: UInt32(rng.next() % 3))
            let next = local.receiving(remote, now: now)
            for time in [local, remote] {
                #expect(next > time || time.wall > now + HLC.maxDrift)
            }
            #expect(next.wall >= now)
            #expect(next.wall <= now + HLC.maxDrift + 1)
        }
    }

    @Test func counterOverflowAdvancesWall() {
        let full = HLC(wall: 10, counter: .max)
        #expect(full.localEvent(now: 5) == HLC(wall: 11, counter: 0))
        #expect(HLC.zero.receiving(full, now: 0) == HLC(wall: 11, counter: 0))
    }
}
