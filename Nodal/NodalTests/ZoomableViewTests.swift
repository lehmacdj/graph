//
//  ZoomableViewTests.swift
//  Nodal
//

import GraphEncryption
@testable import GraphLogStore
import GraphStore
import GraphSync
@testable import Nodal
import SwiftUI
import SyncService
import Testing
import UIKit

/// An image that is mostly blue with a green square in the
/// middle, so that a snapshot can tell whether the whole image is visible.
@MainActor
private func markedImage(size: CGSize) -> UIImage {
    UIGraphicsImageRenderer(size: size).image { context in
        UIColor.systemBlue.setFill()
        context.fill(CGRect(origin: .zero, size: size))
        UIColor.systemGreen.setFill()
        let marker = CGSize(width: size.width / 4, height: size.height / 4)
        context.fill(CGRect(
            x: (size.width - marker.width) / 2,
            y: (size.height - marker.height) / 2,
            width: marker.width,
            height: marker.height
        ))
    }
}

@MainActor
private func snapshot(of view: some View, size: CGSize) async throws -> UIImage {
    let host = UIHostingController(rootView: view)
    // The window belongs to the host app's scene, so it would inherit the
    // status bar inset and shift the content off center.
    host.safeAreaRegions = []
    let window = try await makeWindow(size: size)
    window.rootViewController = host
    window.makeKeyAndVisible()
    host.view.layoutIfNeeded()
    // Let SwiftUI deliver geometry and settle before capturing.
    try await Task.sleep(for: .milliseconds(500))
    return UIGraphicsImageRenderer(bounds: window.bounds).image { context in
        window.layer.render(in: context.cgContext)
    }
}

extension UIImage {
    fileprivate func color(atX x: Int, y: Int) -> (r: Int, g: Int, b: Int)? {
        guard let cgImage,
              let data = cgImage.dataProvider?.data,
              let bytes = CFDataGetBytePtr(data)
        else { return nil }
        let px = Int(CGFloat(x) * scale)
        let py = Int(CGFloat(y) * scale)
        let offset = py * cgImage.bytesPerRow + px * (cgImage.bitsPerPixel / 8)
        guard offset + 2 < CFDataGetLength(data) else { return nil }
        return (Int(bytes[offset]), Int(bytes[offset + 1]), Int(bytes[offset + 2]))
    }
}

/// A `ZoomableView` must zoom to fit as soon as it has measured its content and
/// viewport. Doing this in `onAppear` doesn't work: `onAppear` runs before any
/// geometry has been reported, so the zoom was silently skipped and content was
/// left at actual size, showing a single pixel-level crop of a large image.
@MainActor
@Test func zoomableViewZoomsToFitInitially() async throws {
    let viewport = CGSize(width: 390, height: 800)
    let image = markedImage(size: CGSize(width: 3000, height: 2000))
    let snapshot = try await snapshot(
        of: ZoomableView { Image(uiImage: image) }
            .frame(width: viewport.width, height: viewport.height),
        size: viewport
    )

    // Sanity check that the snapshot captured something at all, so that a
    // blank snapshot can't be mistaken for a zoom failure.
    let corner = try #require(snapshot.color(atX: 2, y: 2))
    let sampled = (0..<20).compactMap {
        snapshot.color(atX: Int(viewport.width) / 2, y: 20 + $0 * 38)
    }
    #expect(sampled.contains { $0 != corner }, "snapshot appears to be blank")

    let center = try #require(
        snapshot.color(atX: Int(viewport.width / 2), y: Int(viewport.height / 2))
    )
    // At fit scale the center marker of the image is visible in the middle of
    // the viewport. At actual size the viewport shows a crop of the image's
    // top left corner instead, which is the edge color.
    #expect(center.g > center.r && center.g > center.b,
            "expected the center of the fitted image to be visible, got \(center)")
}

@MainActor
@Observable
private final class Toggle {
    var isOn = false
}

@MainActor
private final class AppearanceCounter {
    var count = 0
}

private struct PreventSleepingHost: View {
    let toggle: Toggle
    let counter: AppearanceCounter

    var body: some View {
        Color.red
            .onAppear { counter.count += 1 }
            .preventSleeping(toggle.isOn)
    }
}

/// One at a time, since they look at what the whole app has only once.
@MainActor
@Suite(.serialized) struct PreventSleepingTests {
    /// Toggling whether sleep is prevented must not change the structural identity
    /// of the content. `ImageView` toggles it whenever the navigation chrome is
    /// shown or hidden, and a change of identity recreates the `ZoomableView`,
    /// discarding its zoom and scroll position.
    ///
    /// The idle timer must follow the last value however fast the value changes.
    /// Bursts of changes a few milliseconds apart fall between two frames, where
    /// SwiftUI skips actions of `onChange`.
    @Test func togglingPreventSleepingPreservesContentIdentity() async throws {
        #expect(!UIApplication.shared.isIdleTimerDisabled, "something else prevents sleep")
        let toggle = Toggle()
        let counter = AppearanceCounter()
        let host = UIHostingController(
            rootView: PreventSleepingHost(toggle: toggle, counter: counter)
        )
        let window = try await makeWindow(size: CGSize(width: 100, height: 100))
        window.rootViewController = host
        window.makeKeyAndVisible()
        try await eventually("the content to appear", timeout: .seconds(60)) {
            counter.count == 1
        }

        for _ in 0..<20 {
            for _ in 0..<5 {
                toggle.isOn.toggle()
                try await Task.sleep(for: .milliseconds(3))
            }
            try await eventually(
                "the idle timer to be \(toggle.isOn ? "disabled" : "enabled")",
                timeout: .seconds(60)
            ) {
                UIApplication.shared.isIdleTimerDisabled == toggle.isOn
            }
        }
        #expect(counter.count == 1, "content was recreated when toggling")

        window.isHidden = true
        try await eventually("the idle timer to be enabled", timeout: .seconds(60)) {
            !UIApplication.shared.isIdleTimerDisabled
        }
    }

    /// The screen stays on while the engine receives files, and no longer if nothing arrives.
    @Test func screenStaysOnWhileFilesArrive() async throws {
        #expect(!UIApplication.shared.isIdleTimerDisabled, "something else prevents sleep")
        let directory = FileManager.default.temporaryDirectory
            .appending(path: "PreventSleepingTests-\(UUID().uuidString)", directoryHint: .isDirectory)
        defer { try? FileManager.default.removeItem(at: directory) }
        let store = try await LogGraphRepository.createGraph(
            at: directory.appending(path: "g", directoryHint: .isDirectory), options: .app)
        let remote = RemoteOptions(endpoint: "file:///b", bucket: "b", prefix: "p")
        _ = try await SyncSetup(remote: remote.remote, keys: InMemoryGraphKeyStore())
            .add(store, to: InMemoryObjectStore())
        let graph = try await store.graphID()
        let configuration = ConfigurationFile(url: directory.appending(path: "service/config.json"))
        try configuration.change {
            $0.set(GraphConfiguration(
                directory: store.directory.path, ConfiguredGraph(graph, remote: remote)))
        }
        let engine = try await EngineLock.acquire(graph: store.directory)
        defer { withExtendedLifetime(engine) {} }
        // as the engine does, which has a store of its own
        let other = try LogStore(at: store.directory, options: .app)
        func receive(_ done: Int?) async throws {
            try await other.setActivity(EngineActivity(receiving: done.map { .init(done: $0, all: 9) }))
        }
        let window = try await makeWindow(size: CGSize(width: 100, height: 100))
        defer { window.isHidden = true }
        func show(isAwaited: Bool, patience: Duration) {
            let status = GraphSyncStatus(
                store: store,
                context: ServiceContext(
                    configuration: configuration, workingDirectory: directory, keys: InMemoryGraphKeyStore(),
                    credentials: InMemoryCredentialStore()))
            window.rootViewController = UIHostingController(
                rootView: Color.red
                    .modifier(PreventSleepingWhileReceiving(isAwaited: isAwaited, patience: patience))
                    .environment(status))
            window.makeKeyAndVisible()
        }
        func staysOn(_ isOn: Bool, _ comment: String) async throws {
            try await eventually(comment, timeout: .seconds(60)) {
                UIApplication.shared.isIdleTimerDisabled == isOn
            }
        }

        show(isAwaited: true, patience: .seconds(600))
        try await receive(1)
        try await staysOn(true, "the screen to stay on")
        try await receive(nil)
        try await staysOn(false, "the end after the last file")

        try await receive(1)
        try await staysOn(true, "the screen to stay on again")
        show(isAwaited: false, patience: .seconds(600))
        try await staysOn(false, "the end when nobody waits")

        show(isAwaited: true, patience: .milliseconds(500))
        try await staysOn(true, "the screen to stay on for a while")
        try await staysOn(false, "the end since nothing arrives")
        try await receive(2)
        try await staysOn(true, "the screen to stay on for the next file")
    }
}
