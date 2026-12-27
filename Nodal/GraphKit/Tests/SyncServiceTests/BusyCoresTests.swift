import Darwin
import Dispatch
import Foundation
@testable import SyncService
import Testing

/// What the system tells a program arrives while other work keeps every core busy.
///
/// Blocks that never end take all threads of the global queues. So how long something takes
/// doesn't matter: on such a queue, it would never come. Each test has a process of its own,
/// since other tests need these queues.
///
/// Dispatch hands over the first event of a source even then, on a thread that the next one
/// would wait for. So one event is no test.
@Suite(.serialized) struct BusyCoresTests {
    @Test func changedFile() async {
        await #expect(processExitsWith: .success) {
            let url = temporaryDirectory().appending(path: "config.json")
            try Data("{}".utf8).write(to: url)
            keepAllCoresBusy()
            var changes = try FileWatch.changes(of: url).makeAsyncIterator()
            // It is replaced, or written in place.
            for options in [.atomic, [], .atomic, [], .atomic] as [Data.WritingOptions] {
                try Data("{ }".utf8).write(to: url, options: options)
                await changes.next()
            }
            exit(EXIT_SUCCESS)
        }
    }

    /// Up to the end of the service.
    @Test func requestToStop() async {
        await #expect(processExitsWith: .success) {
            let root = temporaryDirectory()
            var context = ServiceContext(
                configuration: ConfigurationFile(url: root.appending(path: "config.json")),
                workingDirectory: root,
                keys: FileGraphKeyStore(url: root.appending(path: "keys.json")),
                credentials: FileCredentialStore(url: root.appending(path: "credentials.json")))
            // The service asks for these once it handles signals.
            context.notifications = {
                kill(getpid(), SIGTERM)
                return AsyncStream(Void.self, { _ in })
            }
            keepAllCoresBusy()
            let (signals, signal) = AsyncStream.makeStream(of: Void.self)
            let handlers = SignalHandlers([SIGUSR1]) { _ in signal.yield() }
            var earlier = signals.makeAsyncIterator()
            for _ in 0..<5 {
                kill(getpid(), SIGUSR1)
                await earlier.next()
            }
            try await ServiceRunner(context: context).run()
            withExtendedLifetime(handlers) {}
            exit(EXIT_SUCCESS)
        }
    }

    @Test func noticeOfAWait() async {
        await #expect(processExitsWith: .success) {
            let file = ConfigurationFile(url: temporaryDirectory().appending(path: "config.json"))
            var second = file
            second.onWait = { exit(EXIT_SUCCESS) }
            keepAllCoresBusy()
            // It waits for the first one, which waits for it.
            func change() throws { try file.change { [second] _ in try second.change { _ in } } }
            try change()
            exit(EXIT_FAILURE)
        }
    }
}

/// Until the process ends.
private func keepAllCoresBusy() {
    for qos in [DispatchQoS.QoSClass.utility, .default] {
        for _ in 0..<1_000 { DispatchQueue.global(qos: qos).async { while true {} } }
    }
    // Only for a failure, which would go on for good.
    Thread.detachNewThread {
        Thread.sleep(forTimeInterval: 300)
        exit(EXIT_FAILURE)
    }
}
