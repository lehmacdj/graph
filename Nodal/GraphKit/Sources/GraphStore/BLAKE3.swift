import CBLAKE3
import Foundation

/// The BLAKE3 hash function (default, unkeyed mode), backed by the official C
/// implementation.
public struct BLAKE3: Sendable {
    private var hasher = blake3_hasher()

    public init() {
        blake3_hasher_init(&hasher)
    }

    public mutating func update(_ bytes: UnsafeRawBufferPointer) {
        guard let base = bytes.baseAddress, !bytes.isEmpty else { return }
        blake3_hasher_update(&hasher, base, bytes.count)
    }

    public mutating func update(_ data: some DataProtocol) {
        for region in data.regions {
            region.withUnsafeBytes { update($0) }
        }
    }

    /// The first `length` bytes of the extendable output (32 is the default
    /// hash length).
    public func finalize(length: Int = 32) -> [UInt8] {
        var copy = hasher
        var out = [UInt8](repeating: 0, count: length)
        out.withUnsafeMutableBufferPointer { buffer in
            blake3_hasher_finalize(&copy, buffer.baseAddress, length)
        }
        return out
    }

    public static func hash(_ data: some DataProtocol, length: Int = 32) -> [UInt8] {
        var hasher = BLAKE3()
        hasher.update(data)
        return hasher.finalize(length: length)
    }
}
