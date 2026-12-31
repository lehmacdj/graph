//
//  GeometryTests.swift
//  Nodal
//
//  Created by Devin Lehmacher on 11/2/25.
//

@testable import Nodal
import SwiftUI
import Testing

@Test(
    arguments: [
        (
            UnitPoint.topLeading,
            CGRect(origin: .zero, size: CGSize(width: 2, height: 2)),
            CGPoint(x: 0, y: 0)
        ),
        (
            .topTrailing,
            CGRect(origin: .zero, size: CGSize(width: 2, height: 2)),
            CGPoint(x: 2, y: 0)
        ),
        (
            .center,
            CGRect(origin: CGPoint(x: 2, y: 2), size: CGSize(width: 2, height: 2)),
            CGPoint(x: 3, y: 3)
        ),
        (
            .center,
            CGRect(origin: CGPoint(x: 2, y: 2), size: CGSize(width: 3, height: 4)),
            CGPoint(x: 3.5, y: 4)
        )

    ]
)
func unitPointPointConversion(args: (UnitPoint, CGRect, CGPoint)) {
    let (unitPoint, rect, point) = args
    #expect(UnitPoint(point, relativeTo: rect) == unitPoint)
}

@Test func vectorArithmetic() {
    #expect(CGVector(dx: 8, dy: 12) / 4 == CGVector(dx: 2, dy: 3))
}

@Test func rectCenterRoundTrip() {
    let rect = CGRect(center: CGPoint(x: 10, y: 20), size: CGSize(width: 4, height: 6))
    #expect(rect == CGRect(x: 8, y: 17, width: 4, height: 6))
    #expect(rect.center == CGPoint(x: 10, y: 20))
}

/// A degenerate rect has no unit space; falling back to the center keeps
/// infinities and NaNs out of the transforms these unit points anchor.
@Test func unitPointRelativeToDegenerateRect() {
    #expect(UnitPoint(CGPoint(x: 50, y: 25), relativeTo: .zero) == .center)
    #expect(
        UnitPoint(
            CGPoint(x: 50, y: 25),
            relativeTo: CGRect(x: 0, y: 0, width: 100, height: 0)
        ) == UnitPoint(x: 0.5, y: 0.5)
    )
}

@MainActor
@Test func aFlowKeepsWhatIsTooWideInItsWidth() async throws {
    var frames: [String: CGRect] = [:]
    let long = String(repeating: "a long tag ", count: 20)
    let window = try await makeWindow(size: CGSize(width: 300, height: 600))
    window.rootViewController = UIHostingController(rootView: FlowLayout(spacing: 4) {
        ForEach(["one", long, "two", "three"], id: \.self) { text in
            Text(text).onGeometryChange(for: CGRect.self) { $0.frame(in: .named("flow")) } action: {
                frames[text] = $0
            }
        }
    }.coordinateSpace(.named("flow")).frame(width: 200))
    window.makeKeyAndVisible()
    defer { window.isHidden = true }
    try await eventually("a layout") { frames.count == 4 }
    let (one, wrapped) = (try #require(frames["one"]), try #require(frames[long]))
    let (two, three) = (try #require(frames["two"]), try #require(frames["three"]))
    #expect(wrapped.minX == 0 && wrapped.maxX <= 200)
    // all of its text shows
    #expect(wrapped.height > 5 * one.height)
    // each row is right below the one before
    #expect(abs(wrapped.minY - one.maxY - 4) < 1 && abs(two.minY - wrapped.maxY - 4) < 1)
    #expect(three.minY == two.minY && three.minX > two.maxX)
}
