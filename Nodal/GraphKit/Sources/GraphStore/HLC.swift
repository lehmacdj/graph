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

    /// Receiver policy: remote timestamps more than this far ahead of the
    /// physical clock are deferred. Not part of any stored format.
    public static let maxDrift: Int64 = 60 * 1000

    public static func < (lhs: HLC, rhs: HLC) -> Bool {
        (lhs.wall, lhs.counter) < (rhs.wall, rhs.counter)
    }

    /// `(wall, counter + 1)`, or `(wall + 1, 0)` if the counter would
    /// overflow.
    public var successor: HLC {
        counter == .max
            ? HLC(wall: wall + 1, counter: 0)
            : HLC(wall: wall, counter: counter + 1)
    }

    /// The clock state after a local event at physical time `now` (ms).
    public func localEvent(now: Int64) -> HLC {
        now > wall ? HLC(wall: now, counter: 0) : successor
    }

    /// The clock state after receiving `remote` at physical time `now`, or
    /// nil if `remote` is more than `maxDrift` ahead of `now`, and ahead of
    /// this clock, and must be deferred.
    public func receiving(
        _ remote: HLC, now: Int64, maxDrift: Int64 = HLC.maxDrift
    ) -> HLC? {
        let (limit, overflow) = now.addingReportingOverflow(maxDrift)
        if !overflow, remote.wall > limit, remote > self { return nil }
        return Swift.max(HLC(wall: now, counter: 0), successor, remote.successor)
    }

    public var description: String { "\(wall).\(counter)" }
}

/// The total order on operations: HLC, then device bytes.
public struct Timestamp: Hashable, Comparable, Sendable {
    public var hlc: HLC
    public var device: DeviceID

    public init(hlc: HLC, device: DeviceID) {
        self.hlc = hlc
        self.device = device
    }

    public static func < (lhs: Timestamp, rhs: Timestamp) -> Bool {
        (lhs.hlc, lhs.device) < (rhs.hlc, rhs.device)
    }
}
