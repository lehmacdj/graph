import Dispatch
import Foundation
@testable import GraphStore
import Testing

@Suite struct DarwinNotificationTests {
    /// `ge` has the same test. With another name in one of them, neither would hear of the other's
    /// changes.
    @Test func hasTheNameOfTheSpecification() throws {
        let docs = SharedVectors.url.deletingLastPathComponent().deletingLastPathComponent()
        let chapter = try String(
            contentsOf: docs.appending(path: "storage-sync/processes-on-one-device.md"),
            encoding: .utf8)
        let parts = chapter.components(separatedBy: "**Notifications.** The Darwin notification `")
        #expect(parts.last?.prefix { $0 != "`" } ?? "" == DarwinNotification.changed)
    }

    /// While other work keeps every core busy, a program still hears of another one's commit.
    ///
    /// Blocks that never end take all threads of the global queue. So how long the
    /// notification takes doesn't matter: on that queue, it would never come. This has a
    /// process of its own, since other tests need the queue. Blocks that wait would be no
    /// load: the system starts more threads for them, up to a limit that also stops its own
    /// part of the delivery.
    @Test func comesWhileEveryCoreIsBusy() async {
        await #expect(processExitsWith: .success) {
            for _ in 0..<1_000 { DispatchQueue.global(qos: .utility).async { while true {} } }
            // Only for a failure, which would go on for good.
            Thread.detachNewThread {
                Thread.sleep(forTimeInterval: 300)
                exit(EXIT_FAILURE)
            }
            let name = "io.github.lehmacdj.graph.test.\(UUID().uuidString)"
            let notifications = DarwinNotification.observe(name)
            DarwinNotification.post(name)
            for await _ in notifications { exit(EXIT_SUCCESS) }
            exit(EXIT_FAILURE)
        }
    }
}
