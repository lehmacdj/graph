import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// A segment in the bucket, as a listing shows it.
public struct RemoteSegment: Sendable, Hashable {
    public var device: DeviceID
    public var positions: ClosedRange<UInt64>
    public var tag: TagPrefix
    /// Of the object, in bytes.
    public var size: Int64

    public init(device: DeviceID, positions: ClosedRange<UInt64>, tag: TagPrefix, size: Int64) {
        self.device = device
        self.positions = positions
        self.tag = tag
        self.size = size
    }

    public var name: ObjectName { .segment(device: device, positions: positions, tag: tag) }

    fileprivate var key: [any SQLBindable] {
        [device, positions.lowerBound, positions.upperBound, tag.bytes]
    }
}

/// What became of a listed segment. It is kept only while the engine runs.
public enum ListedState: Int64, Sendable {
    /// It is to be read.
    case waiting = 0
    /// This device has read it, or one that lists it.
    case read = 1
    case invalid = 2
    /// Of a format version that this program doesn't know.
    case newer = 3
}

/// The segments that the engine has found in the bucket and has yet to read. A
/// graph can have very many, so they are in a temporary table of the
/// connection, which SQLite moves to a file as it grows.
///
/// Each listing has a number, higher than those before it, and so has each
/// round of fetching.
extension LogStore {
    /// To call once before the others.
    public func prepareListings() throws {
        try db.execute(
            """
            CREATE TEMP TABLE IF NOT EXISTS listed (
              device BLOB NOT NULL, first INTEGER NOT NULL, last INTEGER NOT NULL,
              tag BLOB NOT NULL,
              size INTEGER NOT NULL,
              span INTEGER NOT NULL,
              state INTEGER NOT NULL,
              listing INTEGER NOT NULL,           -- the last one that showed it
              round INTEGER NOT NULL DEFAULT 0,   -- the last one that fetched it
              failures INTEGER NOT NULL DEFAULT 0,
              was_junk INTEGER NOT NULL DEFAULT 0,
              PRIMARY KEY (device, last, first, tag)) STRICT, WITHOUT ROWID;
            CREATE INDEX IF NOT EXISTS temp.listed_next ON listed (state, failures, span DESC);
            """)
    }

    /// Forgets what the engine before this one has listed.
    public func forgetListings() throws {
        try db.execute("DROP TABLE IF EXISTS temp.listed")
        try endBlobListing()
    }

    private static let isRead = """
        EXISTS (SELECT 1 FROM main.segment s WHERE s.device = listed.device
          AND s.last = listed.last AND s.first = listed.first AND s.tag = listed.tag)
        """

    /// Adds a page of a listing.
    /// - Parameter end: segments that end above it aren't announced, and are
    ///   left out.
    public func add(
        _ segments: [RemoteSegment], listing: Int64, upTo end: UInt64? = nil
    ) throws {
        try db.savepoint {
            for segment in segments {
                if let end, segment.positions.upperBound > end {
                    try db.run(
                        """
                        UPDATE temp.listed SET listing = ?5
                        WHERE device = ?1 AND first = ?2 AND last = ?3 AND tag = ?4
                        """, segment.key + [listing])
                    continue
                }
                try db.run(
                    """
                    INSERT INTO temp.listed (device, first, last, tag, size, span, listing, state)
                    SELECT ?1, ?2, ?3, ?4, ?5, ?3 - ?2, ?6, EXISTS (
                      SELECT 1 FROM main.segment
                      WHERE device = ?1 AND first = ?2 AND last = ?3 AND tag = ?4)
                    WHERE true
                    ON CONFLICT (device, last, first, tag) DO UPDATE SET
                      listing = excluded.listing, size = excluded.size, round = 0,
                      state = CASE WHEN state <= 1 THEN excluded.state ELSE state END
                    """, segment.key + [segment.size, listing])
            }
        }
    }

    /// Forgets what a finished listing of a log no longer shows.
    /// - Returns: whether that was anything.
    public func finishListing(
        _ listing: Int64, of device: DeviceID, above position: UInt64
    ) throws -> Bool {
        try db.run(
            "DELETE FROM temp.listed WHERE device = ? AND last > ? AND listing < ?",
            [device, position, listing])
        return db.changes > 0
    }

    /// The same for a listing of all logs. What this device has read of segments
    /// that are gone counts no more: the segments that they listed are to be
    /// read themselves if they are there.
    /// - Returns: whether segments are gone that an earlier listing showed, but for
    ///   those that another one lists.
    public func finishListing(_ listing: Int64) async throws -> Bool {
        try db.run("DELETE FROM temp.listed WHERE listing < ?", [listing])
        let hasLost = db.changes > 0
        let gone = """
            SELECT n FROM main.segment s WHERE listed_in IS NULL AND NOT EXISTS (
              SELECT 1 FROM temp.listed l WHERE l.device = s.device AND l.last = s.last
                AND l.first = s.first AND l.tag = s.tag)
            """
        if try db.row(gone + " LIMIT 1") == nil { return hasLost }
        try await transaction(by: .engine) {
            let segments = try db.rows(gone).map { $0.int(0) }
            for segment in segments {
                try db.run("DELETE FROM segment_change WHERE segment = ?", [segment])
                try db.run("DELETE FROM segment WHERE n = ?", [segment])
            }
            // There is no index for these, since only a later program merges
            // segments.
            try db.run(
                """
                DELETE FROM segment WHERE listed_in IS NOT NULL
                  AND listed_in NOT IN (SELECT n FROM segment)
                """)
        }
        try db.run("UPDATE temp.listed SET state = 0 WHERE state = 1 AND NOT \(Self.isRead)")
        return true
    }

    /// The next segment to fetch, which this round won't get again: first those
    /// that haven't failed, and of these the ones with the longest ranges, since
    /// they may list others.
    /// - Parameter device: only segments of its log.
    public func nextListed(round: Int64, of device: DeviceID? = nil) throws -> RemoteSegment? {
        guard let row = try db.row(
            """
            SELECT device, first, last, tag, size FROM temp.listed WHERE state = 0 AND round < ?1
              AND (?2 IS NULL OR device = ?2)
            ORDER BY failures, span DESC LIMIT 1
            """, [round, device.map { SQLValue.blob($0.bytes) } ?? .null])
        else { return nil }
        let segment = RemoteSegment(
            device: DeviceID(uncheckedBytes: row.blob(0)), positions: row.uint(1)...row.uint(2),
            tag: TagPrefix(uncheckedBytes: row.blob(3)), size: row.int(4))
        try update(segment, "round = ?5", [round])
        return segment
    }

    private func update(
        _ segment: RemoteSegment, _ change: String, _ arguments: [any SQLBindable] = []
    ) throws {
        try db.run(
            """
            UPDATE temp.listed SET \(change)
            WHERE device = ?1 AND first = ?2 AND last = ?3 AND tag = ?4
            """, segment.key + arguments)
    }

    public func setListed(_ segment: RemoteSegment, _ state: ListedState) throws {
        try update(segment, "state = ?5", [state.rawValue])
    }

    /// Records that a segment has been read, and with it those that it lists.
    public func setListedAsRead(_ segment: RemoteSegment, lists: [LogSegment.Listed]) throws {
        try setListed(segment, .read)
        for listed in lists {
            try setListed(
                RemoteSegment(
                    device: segment.device, positions: listed.positions, tag: listed.tag, size: 0),
                .read)
        }
    }

    /// Records that a segment couldn't be fetched, so that others come first
    /// next time.
    /// - Returns: whether it was junk for the second time, and so is invalid.
    public func noteFailure(of segment: RemoteSegment, isJunk: Bool) throws -> Bool {
        try update(segment, "failures = failures + 1")
        guard isJunk else { return false }
        let wasJunk = try db.row(
            """
            SELECT was_junk FROM temp.listed
            WHERE device = ? AND first = ? AND last = ? AND tag = ?
            """, segment.key)?.int(0) == 1
        try update(segment, wasJunk ? "state = 2" : "was_junk = 1")
        return wasJunk
    }

    /// Has the segments that couldn't be used fetched once more each.
    public func retryInvalidSegments() throws {
        try db.run("UPDATE temp.listed SET state = 0 WHERE state = 2")
    }

    /// Whether a segment of the device's log waits.
    public func isWaiting(for device: DeviceID) throws -> Bool {
        try db.row(
            "SELECT 1 FROM temp.listed WHERE state = 0 AND device = ? LIMIT 1", [device]) != nil
    }

    /// The last position in the device's log that a listed segment has which this
    /// device has read, or 0.
    public func lastListedAsRead(of device: DeviceID) throws -> UInt64 {
        try db.row(
            "SELECT max(last) FROM temp.listed WHERE state = 1 AND device = ?", [device]
        )?[0].int64.map(UInt64.init) ?? 0
    }

    /// Records how far this device has read a log.
    public func recordReading(of device: DeviceID, to position: UInt64) async throws {
        try await transaction(by: .engine) {
            try db.run(
                "UPDATE device SET read_to = ? WHERE device = ?", [position, device])
        }
        announceChange()
    }

    public func hasListed(_ state: ListedState) throws -> Bool {
        try db.row("SELECT 1 FROM temp.listed WHERE state = ? LIMIT 1", [state.rawValue]) != nil
    }

    /// Records for each of these logs that it has been read as far as it is
    /// announced, unless one of its segments still waits. Ends the use of a
    /// listing.
    public func finishReading(_ logs: [UnreadLog]) async throws {
        try db.run("DELETE FROM temp.listed WHERE state = 1")
        let read = try logs.filter {
            try db.row(
                "SELECT 1 FROM temp.listed WHERE device = ? AND last <= ? AND state = 0 LIMIT 1",
                [$0.device, $0.count]) == nil
        }
        if read.isEmpty { return }
        try await transaction(by: .engine) {
            for log in read {
                try db.run(
                    "UPDATE device SET read_to = ?1 WHERE device = ?2 AND count = ?1",
                    [log.count, log.device])
            }
        }
        announceChange()
    }
}
