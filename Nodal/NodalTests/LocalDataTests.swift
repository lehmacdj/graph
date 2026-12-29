//
//  LocalDataTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/27/26.
//

import Foundation
import ImageIO
@testable import Nodal
import Testing
import UIKit

@Suite struct LocalDataTests {
    private let detail = ShownData.Detail(pixels: 300, bytes: 1_000)

    private func file(_ data: Data) throws -> URL {
        let url = FileManager.default.temporaryDirectory.appending(path: "LocalDataTests-\(UUID().uuidString)")
        try data.write(to: url)
        return url
    }

    /// The file is larger than the memory, so reading all of it would fail.
    @Test func aLargeTextShowsItsFirstPart() async throws {
        let url = try file(Data(String(repeating: "a", count: 5_000).utf8))
        defer { try? FileManager.default.removeItem(at: url) }
        let handle = try FileHandle(forWritingTo: url)
        try handle.truncate(atOffset: 1 << 38)
        try handle.close()
        let data = try LocalData(file: url)
        let start = try data.start(1_000)
        #expect(start.bytes.count == 1_000 && start.wholeSize == 1 << 38)
        let shown = try await DataReader.opened.read(data, detail)
        #expect(shown == .text(String(repeating: "a", count: 999), wholeSize: 1 << 38))
    }

    @Test(arguments: [1_000, 1_001]) func aTextIsWholeUpToTheLimit(count: Int) async throws {
        let text = String(repeating: "a", count: count)
        let shown = try await DataReader.opened.read(LocalData(Data(text.utf8)), detail)
        #expect(shown == (count == 1_000 ? .text(text, wholeSize: nil) : .text(String(text.prefix(999)), wholeSize: 1_001)))
    }

    /// Whatever byte the cut is at, what is left are whole characters, and at most one is missing that was
    /// whole.
    @Test func aCutLeavesNoPartOfACharacter() throws {
        let text = "aé漢e\u{301}👩‍👩‍👧\r\n🇩🇪b"
        let bytes = Data(text.utf8)
        for count in "aé漢".utf8.count..<bytes.count {
            let part = try #require(bytes.prefix(count).textBeforeCut)
            #expect(Array(text).starts(with: Array(part)), "cut after \(count) bytes")
            let whole = text.indices.count { text[...$0].utf8.count <= count }
            #expect(part.count >= whole - 1, "cut after \(count) bytes")
        }
        // one character, however long
        #expect(Data(("e" + String(repeating: "\u{301}", count: 9)).utf8).textBeforeCut == "")
        #expect(Data("a\0bc".utf8).textBeforeCut == nil)
    }

    /// Only what more bytes can complete is a character that the cut went through.
    @Test func illegalBytesAtTheCutAreNoText() {
        let illegal: [[UInt8]] = [
            [0xFF], [0xF8], [0xF5], [0xC0], [0xC1], [0x80], [0xE0, 0x80], [0xED, 0xA0], [0xF0, 0x80],
            [0xF4, 0x90], [0xE2, 0x41], [0xFF, 0xFE, 0x41, 0x41],
        ]
        for end in illegal { #expect((Data("abcd".utf8) + end).textBeforeCut == nil, "\(end)") }
        let cut: [[UInt8]] = [
            [0xC2], [0xE0], [0xE0, 0xA0], [0xED], [0xED, 0x9F], [0xF0], [0xF0, 0x90, 0x80], [0xF4], [0xF4, 0x8F],
        ]
        for end in cut { #expect((Data("abcd".utf8) + end).textBeforeCut == "abc", "\(end)") }
    }

    /// The file of a graph of node files can change between being found and being read.
    @Test func aFileIsAsLargeAsWhenItIsRead() async throws {
        let (small, large) = ("hello", String(repeating: "é", count: 5_000))
        for (before, after) in [(small, large), (large, small)] {
            let url = try file(Data(before.utf8))
            defer { try? FileManager.default.removeItem(at: url) }
            let data = try LocalData(file: url)
            try Data(after.utf8).write(to: url)
            let shown = try await DataReader.opened.read(data, detail)
            #expect(shown == (after == small
                ? .text(small, wholeSize: nil) : .text(String(large.prefix(499)), wholeSize: 10_000)))
        }
    }

    @Test func whatNobodyWaitsForIsSkipped() async throws {
        let data = LocalData(Data("a".utf8))
        let (gate, open) = AsyncStream.makeStream(of: Void.self)
        let reading = Task {
            for await _ in gate { break }
            return try await DataReader.opened.read(data, .full)
        }
        reading.cancel()
        open.finish()
        await #expect(throws: CancellationError.self) { try await reading.value }
    }

    @Test func aLargeImageHasFewerPixels() async throws {
        let format = UIGraphicsImageRendererFormat()
        format.scale = 1
        let original = UIGraphicsImageRenderer(size: CGSize(width: 900, height: 600), format: format).image {
            UIColor.red.setFill()
            $0.fill(CGRect(x: 0, y: 0, width: 900, height: 600))
        }
        let jpeg = NSMutableData()
        let destination = try #require(CGImageDestinationCreateWithData(jpeg, "public.jpeg" as CFString, 1, nil))
        // turned by a quarter when it is shown
        let turned = [kCGImagePropertyOrientation: CGImagePropertyOrientation.right.rawValue] as CFDictionary
        CGImageDestinationAddImage(destination, try #require(original.cgImage), turned)
        #expect(CGImageDestinationFinalize(destination))
        let url = try file(jpeg as Data)
        defer { try? FileManager.default.removeItem(at: url) }

        for (pixels, shownSize) in [(300, CGSize(width: 200, height: 300)), (5_000, CGSize(width: 600, height: 900))] {
            let shown = try await DataReader.thumbnails.image(LocalData(file: url), pixels: pixels, place: 0)
            guard case .image(let image, let size) = shown else {
                Issue.record("not an image")
                return
            }
            #expect(image.size == shownSize)
            #expect(size == CGSize(width: 600, height: 900))
        }
    }

    /// As that of some scans. The pixels are shown as they are, turned and not stretched.
    @Test(arguments: [(72, 144), (144, 72)], [CGImagePropertyOrientation.up, .right])
    func aResolutionThatDiffersByDirectionStretchesNothing(
        resolution: (across: Int, along: Int), orientation: CGImagePropertyOrientation
    ) async throws {
        let format = UIGraphicsImageRendererFormat()
        format.scale = 1
        // red above blue
        let original = UIGraphicsImageRenderer(size: CGSize(width: 900, height: 1_200), format: format).image {
            UIColor.red.setFill()
            $0.fill(CGRect(x: 0, y: 0, width: 900, height: 600))
            UIColor.blue.setFill()
            $0.fill(CGRect(x: 0, y: 600, width: 900, height: 600))
        }
        let jpeg = NSMutableData()
        let destination = try #require(CGImageDestinationCreateWithData(jpeg, "public.jpeg" as CFString, 1, nil))
        CGImageDestinationAddImage(destination, try #require(original.cgImage), [
            kCGImagePropertyDPIWidth: resolution.across, kCGImagePropertyDPIHeight: resolution.along,
            kCGImagePropertyOrientation: orientation.rawValue,
        ] as CFDictionary)
        #expect(CGImageDestinationFinalize(destination))

        guard case .image(let image, let size) = try await DataReader.thumbnails.image(
            LocalData(jpeg as Data), pixels: 400, place: 0)
        else {
            Issue.record("not an image")
            return
        }
        let isUp = orientation == .up
        #expect(image.size == (isUp ? CGSize(width: 300, height: 400) : CGSize(width: 400, height: 300)))
        #expect(size == (isUp ? CGSize(width: 900, height: 1_200) : CGSize(width: 1_200, height: 900)))
        func isRed(_ x: CGFloat, _ y: CGFloat) throws -> Bool {
            let pixel = UIGraphicsImageRenderer(size: CGSize(width: 1, height: 1), format: format).image { _ in
                image.draw(at: CGPoint(x: -x * image.size.width, y: -y * image.size.height))
            }
            let drawn = try #require(pixel.cgImage), bytes = try #require(drawn.dataProvider?.data) as Data
            return drawn.bitmapInfo.contains(.byteOrder32Little) ? bytes[2] > bytes[0] : bytes[0] > bytes[2]
        }
        // turned by a quarter to the right, what was above is on the right
        #expect(try isUp ? isRed(0.5, 0.2) : isRed(0.8, 0.5))
        #expect(try !(isUp ? isRed(0.5, 0.8) : isRed(0.2, 0.5)))
    }

    /// ImageIO would show its first page.
    @Test func aDocumentIsNoImage() async throws {
        let pdf = UIGraphicsPDFRenderer(bounds: CGRect(x: 0, y: 0, width: 100, height: 100)).pdfData {
            $0.beginPage()
        }
        #expect(try await DataReader.opened.read(LocalData(pdf), .full) == .unknown(size: UInt64(pdf.count)))
    }

    /// A file that was written again is other data, also at the same place.
    @Test func aChangedFileIsOtherData() throws {
        let url = try file(Data("a".utf8))
        defer { try? FileManager.default.removeItem(at: url) }
        let data = try LocalData(file: url)
        #expect(try LocalData(file: url) == data)
        try Data("bc".utf8).write(to: url)
        #expect(try LocalData(file: url) != data)
        try FileManager.default.removeItem(at: url)
        #expect(throws: (any Error).self) { try LocalData(file: url) }
    }
}
