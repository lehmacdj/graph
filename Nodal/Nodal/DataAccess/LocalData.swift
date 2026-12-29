//
//  LocalData.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import ImageIO
import UIKit
import UniformTypeIdentifiers

/// Data that is on this device. A file, which can have any size, stays where it is: showing it reads
/// no more than that needs.
struct LocalData: Equatable, Sendable {
    private enum Source: Equatable, Sendable {
        case memory(Data)
        case file(URL, FileIdentity)
    }

    private let source: Source

    init(_ data: Data) { source = .memory(data) }

    /// Throws if the file can't be read.
    init(file: URL) throws {
        try FileHandle(forReadingFrom: file).close()
        guard let identity = FileIdentity(file) else { throw CocoaError(.fileReadNoSuchFile) }
        source = .file(file, identity)
    }

    /// The first bytes, at most `limit`, and how many there are in all. A file is asked for that while it
    /// is read, since it can have changed after it was found.
    func start(_ limit: Int) throws -> (bytes: Data, wholeSize: UInt64) {
        switch source {
        case .memory(let data): return (data.prefix(limit), UInt64(data.count))
        case .file(let url, _):
            let file = try FileHandle(forReadingFrom: url)
            defer { try? file.close() }
            let bytes = try file.read(upToCount: limit) ?? Data()
            return (bytes, bytes.count < limit ? UInt64(bytes.count) : try file.seekToEnd())
        }
    }

    fileprivate var imageSource: CGImageSource? {
        let options = [kCGImageSourceShouldCache: false] as CFDictionary
        return switch source {
        case .memory(let data): CGImageSourceCreateWithData(data as CFData, options)
        case .file(let url, _): CGImageSourceCreateWithURL(url as CFURL, options)
        }
    }
}

/// What the app shows of data.
enum ShownData: Equatable, Sendable {
    /// Perhaps with fewer pixels than the data has, whose number `size` is.
    case image(UIImage, size: CGSize)
    /// `wholeSize` is the size of the data in bytes if the text is only its first part.
    case text(String, wholeSize: UInt64?)
    case unknown(size: UInt64)

    /// How much of data is shown, and so how much memory that takes.
    struct Detail: Sendable {
        /// On the longer side of an image.
        let pixels: Int
        /// Of a text.
        let bytes: Int

        /// As many pixels as the longer side of a screen has, with some left for zooming in.
        static let full = Detail(pixels: 4_096, bytes: 500_000)
        /// For a row with an image 120 points high.
        static let preview = Detail(pixels: 800, bytes: 2_000)
    }
}

/// Reads data away from the main actor, only so much at once that large images don't add up in memory.
/// What nobody waits for any more is skipped, and throws `CancellationError`.
///
/// The rows of a list ask in no useful order (SwiftUI starts the tasks of the lowest one first), so of
/// what waits, the row with the lowest place is next.
actor DataReader {
    /// Four at once take a third of the time of one by one. Each takes up to 20 MB while it is made, also of
    /// an image with 48 megapixels. More would take the threads that the rest of the app needs, since the
    /// system has only one for each core.
    static let thumbnails = DataReader(atOnce: 4)
    /// What is shown large: such an image can take 400 MB while it is made. Never waits for thumbnails.
    static let opened = DataReader(atOnce: 1)

    nonisolated let atOnce: Int
    private var free: Int
    private(set) var waiting: [(place: Int, turn: CheckedContinuation<Void, Never>)] = []

    init(atOnce: Int) { (self.atOnce, free) = (atOnce, atOnce) }

    func read(_ data: LocalData, _ detail: ShownData.Detail) async throws -> ShownData {
        try await inTurn(place: 0) { try Self.read(data, detail) }
    }

    /// Nil if the data isn't an image.
    func image(_ data: LocalData, pixels: Int, place: Int) async throws -> ShownData? {
        try await inTurn(place: place) { try Self.image(data, pixels: pixels) }
    }

    /// Runs `read` off this actor, so that others can ask meanwhile.
    func inTurn<Value: Sendable>(
        place: Int, _ read: @concurrent @Sendable () async throws -> Value
    ) async throws -> Value {
        if free > 0 {
            free -= 1
        } else {
            await withCheckedContinuation { waiting.append((place, $0)) }
        }
        defer {
            if let next = waiting.indices.min(by: { waiting[$0].place < waiting[$1].place }) {
                // it takes over from this one, so that nobody comes between
                waiting.remove(at: next).turn.resume()
            } else {
                free += 1
            }
        }
        try Task.checkCancellation()
        return try await read()
    }

    private static func read(_ data: LocalData, _ detail: ShownData.Detail) throws -> ShownData {
        if let image = try image(data, pixels: detail.pixels) { return image }
        let (start, size) = try data.start(detail.bytes)
        let isWhole = UInt64(start.count) >= size
        guard let text = isWhole ? start.text : start.textBeforeCut else { return .unknown(size: size) }
        return .text(text, wholeSize: isWhole ? nil : size)
    }

    private static func image(_ data: LocalData, pixels: Int) throws -> ShownData? {
        guard let source = data.imageSource,
              // ImageIO also reads PDF documents
              let type = CGImageSourceGetType(source), UTType(type as String)?.conforms(to: .image) == true
        else { return nil }
        let index = CGImageSourceGetPrimaryImageIndex(source)
        // ImageIO could also turn the image, but would then stretch one whose resolution differs by
        // direction, as that of some scans does.
        let options = [
            kCGImageSourceCreateThumbnailFromImageAlways: true,
            kCGImageSourceShouldCacheImmediately: true,
            kCGImageSourceThumbnailMaxPixelSize: pixels,
        ] as CFDictionary
        guard let image = CGImageSourceCreateThumbnailAtIndex(source, index, options) else { return nil }
        let properties = CGImageSourceCopyPropertiesAtIndex(source, index, nil) as? [CFString: Any]
        let orientation = (properties?[kCGImagePropertyOrientation] as? UInt32)
            .flatMap(CGImagePropertyOrientation.init) ?? .up
        let shown = UIImage(cgImage: image, scale: 1, orientation: UIImage.Orientation(orientation))
        guard let width = properties?[kCGImagePropertyPixelWidth] as? CGFloat,
              let height = properties?[kCGImagePropertyPixelHeight] as? CGFloat
        else { return .image(shown, size: shown.size) }
        let isTurned = [.left, .leftMirrored, .right, .rightMirrored].contains(orientation)
        return .image(
            shown, size: isTurned ? CGSize(width: height, height: width) : CGSize(width: width, height: height))
    }
}

private extension UIImage.Orientation {
    init(_ orientation: CGImagePropertyOrientation) {
        self = switch orientation {
        case .up: .up
        case .upMirrored: .upMirrored
        case .down: .down
        case .downMirrored: .downMirrored
        case .left: .left
        case .leftMirrored: .leftMirrored
        case .right: .right
        case .rightMirrored: .rightMirrored
        }
    }
}

extension Data {
    /// The text that this is, if it is one. With the character U+0000 it isn't, as in `ge`.
    var text: String? {
        guard let text = String(data: self, encoding: .utf8), !text.unicodeScalars.contains("\0") else {
            return nil
        }
        return text
    }

    /// The text that this is the beginning of, if it is one, without its last character, which the cut
    /// may have gone through.
    var textBeforeCut: String? {
        // the first byte of a code point has as many leading ones as the code point has bytes, or none if
        // that is its only one, and each other byte has one
        guard let last = suffix(4).lastIndex(where: { (~$0).leadingZeroBitCount != 1 }) else { return nil }
        let missing = (~self[last]).leadingZeroBitCount - distance(from: last, to: endIndex)
        // some bytes begin no code point: then neither the lowest nor the highest that can follow make one
        if missing > 0, ![0x80, 0xBF].contains(where: { next in
            String(data: self[last...] + Data(repeating: next, count: missing), encoding: .utf8) != nil
        }) { return nil }
        // what follows the cut may belong to the same character as the last code point
        return (missing > 0 ? self[..<last] : self).text.map { String($0.dropLast()) }
    }
}
