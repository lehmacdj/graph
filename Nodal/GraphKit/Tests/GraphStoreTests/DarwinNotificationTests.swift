import Dispatch
import Foundation
@testable import GraphStore
import Testing

@Suite struct DarwinNotificationTests {
    /// While the global queues have no thread to spare, as when other work keeps every
    /// core busy, a program still hears of another one's commit.
    ///
    /// More blocks than the global queues get threads wait there for good. So how long the
    /// notification takes doesn't matter: on such a queue, it would never come. This has a
    /// process of its own, since other tests need these queues.
    @Test func comesWhileTheGlobalQueuesAreFull() async {
        await #expect(processExitsWith: .success) {
            let end = DispatchSemaphore(value: 0)
            for _ in 0..<1_000 { DispatchQueue.global(qos: .utility).async { end.wait() } }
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
