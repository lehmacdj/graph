import GraphStore
import Testing

@Suite struct HLCLawTests {
    @Test func localEventsStrictlyIncrease() {
        var rng = SplitMix64(seed: 7)
        var clock = HLC.zero
        for _ in 0..<10_000 {
            let now = Int64(rng.next() % 1000)
            let next = clock.localEvent(now: now)
            #expect(next > clock)
            #expect(next.wall >= now)
            clock = next
        }
    }

    @Test func receiveDominatesBothAndStaysNearNow() {
        var rng = SplitMix64(seed: 11)
        for _ in 0..<10_000 {
            let now = 1_000_000 + Int64(rng.next() % 1_000_000)
            let local = HLC(wall: now - 500_000 + Int64(rng.next() % 1_000_000),
                            counter: UInt32(rng.next() % 3))
            let remote = HLC(wall: now - 500_000 + Int64(rng.next() % 600_000),
                             counter: UInt32(rng.next() % 3))
            guard let next = local.receiving(remote, now: now) else {
                #expect(remote.wall > now + HLC.maxDrift)
                continue
            }
            #expect(next > local)
            #expect(next > remote)
            #expect(next.wall <= max(now, local.wall, remote.wall) + 1)
        }
    }

    @Test func counterOverflowAdvancesWall() {
        let full = HLC(wall: 10, counter: .max)
        #expect(full.localEvent(now: 5) == HLC(wall: 11, counter: 0))
        #expect(HLC.zero.receiving(full, now: 0) == HLC(wall: 11, counter: 0))
    }
}
