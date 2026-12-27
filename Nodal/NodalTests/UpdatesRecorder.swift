//
//  UpdatesRecorder.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/23/26.
//

import Foundation
@testable import Nodal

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
        timeout: Duration = .seconds(10),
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

/// Waits until `condition` holds, checking every 20 ms.
func eventually(
    _ description: String, timeout: Duration = .seconds(10), _ condition: () async throws -> Bool
) async throws {
    let deadline = ContinuousClock.now + timeout
    while try await !condition() {
        guard ContinuousClock.now < deadline else { throw TimedOut(description: "timed out waiting for \(description)") }
        try await Task.sleep(for: .milliseconds(20))
    }
}
