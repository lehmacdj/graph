import Foundation
import GraphStore

/// Bytes that are read in pieces, so that a large operation or segment is
/// never held whole: a file, or the stored rows of an operation.
public struct ByteSource {
    public let count: Int
    private let readBytes: (Range<Int>) throws -> Data

    /// `read` returns exactly the bytes in the range, which is within
    /// `0..<count`.
    public init(count: Int, read: @escaping (Range<Int>) throws -> Data) {
        self.count = count
        readBytes = read
    }

    public init(_ data: Data) {
        self.init(count: data.count) { range in
            data[(data.startIndex + range.lowerBound)..<(data.startIndex + range.upperBound)]
        }
    }

    public func read(_ range: Range<Int>) throws -> Data {
        let bytes = try readBytes(range)
        precondition(bytes.count == range.count, "a source returned too few or too many bytes")
        return bytes
    }

    /// The part of these bytes in the range.
    public func slice(_ range: Range<Int>) -> ByteSource {
        precondition(range.lowerBound >= 0 && range.upperBound <= count)
        return ByteSource(count: range.count) { part in
            try readBytes(
                (range.lowerBound + part.lowerBound)..<(range.lowerBound + part.upperBound))
        }
    }
}

/// Bytes that aren't the CBOR that the format uses, or that hold an item over
/// the item cap.
struct MalformedBytes: Error {
    let reason: String
}

/// Reads CBOR items one after another from a window of the bytes
/// (docs/storage-sync-next/operations.md, Decoding).
package struct ItemReader {
    /// The largest item, encoded, and so the size of the window. **Permanent**
    /// for `ops/v1/`.
    package static let itemCap = 4 * 1_024 * 1_024 - 64 * 1_024

    private let source: ByteSource
    private let itemCap: Int
    private var window: [UInt8] = []
    /// Where the window starts in the source.
    private var windowStart = 0
    private var positionInWindow = 0

    /// Only tests choose another item cap.
    init(_ source: ByteSource, itemCap: Int = ItemReader.itemCap) {
        self.source = source
        self.itemCap = itemCap
    }

    var position: Int { windowStart + positionInWindow }
    var remaining: Int { source.count - position }

    /// Moves the window so that it starts at the current position.
    private mutating func moveWindow() throws {
        let start = position
        window = [UInt8](try source.read(start..<(start + min(itemCap, remaining))))
        windowStart = start
        positionInWindow = 0
    }

    /// Runs `decode` on the window, and again after moving the window if it
    /// may have failed only because the window ended.
    private mutating func decoding<T>(
        _ decode: ([UInt8], inout Int) throws(CBORDecodingError) -> T
    ) throws -> T {
        if let value = try? decode(window, &positionInWindow) { return value }
        if window.isEmpty || positionInWindow > 0 { try moveWindow() }
        do {
            return try decode(window, &positionInWindow)
        } catch {
            if window.count < remaining, error.isAtEnd {
                throw MalformedBytes(
                    reason: "An item at byte \(position) is larger than \(itemCap) bytes")
            }
            throw MalformedBytes(reason: "At byte \(position): \(error)")
        }
    }

    /// The next item, which is inside `depth` arrays, maps and tags.
    mutating func item(depth: Int) throws -> CBOR {
        try decoding { bytes, position throws(CBORDecodingError) in
            try CBOR.decodeItem(in: bytes, at: &position, depth: depth)
        }
    }

    /// The next item with its encoding.
    mutating func itemWithEncoding(depth: Int) throws -> (item: CBOR, encoding: Data) {
        try decoding { bytes, position throws(CBORDecodingError) in
            let start = position
            let item = try CBOR.decodeItem(in: bytes, at: &position, depth: depth)
            return (item, Data(bytes[start..<position]))
        }
    }

    /// The major type of the next item, or nil at the end.
    mutating func nextMajorType() throws -> UInt8? {
        if remaining == 0 { return nil }
        if positionInWindow == window.count { try moveWindow() }
        return window[positionInWindow] >> 5
    }

    /// Reads the head of an array, map or string and returns its argument, or
    /// nil if the next item has another major type.
    mutating func head(_ major: UInt8) throws -> UInt64? {
        guard try nextMajorType() == major else { return nil }
        return try decoding { bytes, position throws(CBORDecodingError) in
            try CBOR.decodeHead(in: bytes, at: &position).argument
        }
    }

    /// The head of an array or map with at least `bytesPerElement` bytes for
    /// each element it announces.
    mutating func countHead(_ major: UInt8, bytesPerElement: Int) throws -> Int? {
        guard let count = try head(major) else { return nil }
        guard count <= UInt64(remaining / bytesPerElement) else {
            throw MalformedBytes(
                reason: "At byte \(position): \(count) elements don't fit in the bytes left")
        }
        return Int(count)
    }

    /// Skips bytes that something else reads.
    mutating func skip(_ count: Int) {
        let target = position + count
        precondition(count >= 0 && target <= source.count)
        if target <= windowStart + window.count {
            positionInWindow = target - windowStart
        } else {
            window = []
            windowStart = target
            positionInWindow = 0
        }
    }

    func checkEnd() throws {
        guard remaining == 0 else {
            throw MalformedBytes(reason: "There are \(remaining) bytes after the end")
        }
    }
}

extension CBORDecodingError {
    /// Whether the bytes ended inside an item, so that more might complete it.
    fileprivate var isAtEnd: Bool { reason == .truncated || reason == .lengthTooLarge }
}
