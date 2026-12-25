/// A hybrid logical clock timestamp (**permanent**): milliseconds since the
/// Unix epoch and a counter.
public struct HLC: Hashable, Comparable, Sendable, CustomStringConvertible {
    /// Milliseconds since 1970, or before it.
    public var wall: Int64
    public var counter: UInt32

    public init(wall: Int64, counter: UInt32) {
        self.wall = wall
        self.counter = counter
    }

    public static let zero = HLC(wall: 0, counter: 0)

    /// Times more than this far ahead of the physical clock don't move a
    /// device's clock, in milliseconds. Not part of any stored format.
    public static let maxDrift: Int64 = 60 * 1000

    public static func < (lhs: HLC, rhs: HLC) -> Bool {
        (lhs.wall, lhs.counter) < (rhs.wall, rhs.counter)
    }

    /// `(wall, counter + 1)`, or `(wall + 1, 0)` if the counter would
    /// overflow. Nil at the end of the range.
    var successor: HLC? {
        if counter < .max { return HLC(wall: wall, counter: counter + 1) }
        return wall < .max ? HLC(wall: wall + 1, counter: 0) : nil
    }

    /// Whether it is too far ahead of the physical time `now` to count.
    private func isFarAhead(of now: Int64) -> Bool {
        let (limit, overflow) = now.addingReportingOverflow(Self.maxDrift)
        return !overflow && wall > limit
    }

    /// The clock state after a local event at physical time `now` (ms). Nil if
    /// there is no later time.
    public func localEvent(now: Int64) -> HLC? {
        now > wall || isFarAhead(of: now) ? HLC(wall: now, counter: 0) : successor
    }

    /// The clock state after applying a change of time `remote` at physical
    /// time `now`.
    public func receiving(_ remote: HLC, now: Int64) -> HLC {
        [self, remote].filter { !$0.isFarAhead(of: now) }.compactMap(\.successor)
            .reduce(HLC(wall: now, counter: 0), Swift.max)
    }

    public var description: String { "\(wall).\(counter)" }
}
