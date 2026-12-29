//
//  UpdatesRecorder.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/23/26.
//

import Foundation
@testable import Nodal
import UIKit

/// How long a test waits for something before it counts as hanging. Tests run side by side, and dozens of
/// them create graphs, whose flushes to the disk block the threads that all tasks share: on a busy disk
/// nothing else runs for more than 10 seconds.
let longestWait = Duration.seconds(60)

struct TimedOut: Error, CustomStringConvertible {
    let description: String
}

extension LocalData {
    /// All of it.
    var bytes: Data? { try? start(.max).bytes }
}

/// Records the values of an `updates(computeValue:)` sequence so a test can wait for one.
final class Recorder<T: Sendable>: Sendable {
    private let stream: AsyncThrowingStream<T, any Error>
    private let task: Task<Void, Never>

    init(_ repository: any GraphRepository, computeValue: @escaping ComputeValueClosure<T>) async {
        let (stream, continuation) = AsyncThrowingStream<T, any Error>.makeStream()
        self.stream = stream
        let updates = await repository.updates(computeValue: computeValue)
        task = Task {
            do {
                for try await value in updates {
                    continuation.yield(value)
                }
                continuation.finish()
            } catch {
                continuation.finish(throwing: error)
            }
        }
    }

    deinit {
        task.cancel()
    }

    /// The next value (from now on) that satisfies `predicate`.
    func value(
        _ description: String,
        timeout: Duration = longestWait,
        where predicate: @escaping @Sendable (T) -> Bool
    ) async throws -> T {
        try await withThrowingTaskGroup(of: T?.self) { [stream] group in
            group.addTask {
                for try await value in stream where predicate(value) {
                    return value
                }
                return nil
            }
            group.addTask {
                try await Task.sleep(for: timeout)
                throw TimedOut(description: "timed out waiting for \(description)")
            }
            defer { group.cancelAll() }
            guard let value = try await group.next() ?? nil else {
                throw TimedOut(description: "updates ended while waiting for \(description)")
            }
            return value
        }
    }
}

/// A window in the scene of the test host, which connects a moment after the first tests begin.
/// - Parameter size: that of the screen if nil.
@MainActor
func makeWindow(size: CGSize? = nil) async throws -> UIWindow {
    func scene() -> UIWindowScene? {
        UIApplication.shared.connectedScenes.lazy.compactMap { $0 as? UIWindowScene }.first
    }
    try await eventually("the window scene of the test host", timeout: .seconds(20)) { scene() != nil }
    guard let scene = scene() else { throw TimedOut(description: "the window scene is gone") }
    let window = UIWindow(windowScene: scene)
    if let size { window.frame = CGRect(origin: .zero, size: size) }
    return window
}

/// Waits until `condition` holds, checking every 20 ms.
nonisolated(nonsending) func eventually(
    _ description: String, timeout: Duration = longestWait,
    _ condition: nonisolated(nonsending) () async throws -> Bool
) async throws {
    let deadline = ContinuousClock.now + timeout
    while try await !condition() {
        guard ContinuousClock.now < deadline else { throw TimedOut(description: "timed out waiting for \(description)") }
        try await Task.sleep(for: .milliseconds(20))
    }
}
