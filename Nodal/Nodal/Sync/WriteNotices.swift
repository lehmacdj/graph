//
//  WriteNotices.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/23/26.
//

import GraphLogStore
import SwiftUI
import UIKit

/// What the user is told of writes that go on, over any screen
/// (docs/storage-sync-next/writing-and-applying-changes.md, Long transactions).
@MainActor
@Observable
final class WriteNotices {
    static let shared = WriteNotices()

    /// How many writes wait for what.
    private var waits: [LogStore.Wait: Int] = [:]
    private(set) var hasLargeChange = false
    /// Failures of the user's edits, whose screens may be gone.
    private(set) var failures: [WriteProblem] { didSet { save() } }
    /// The titles of the writes that go on.
    private var running: [UUID: String] = [:] { didSet { save() } }

    private let defaults: UserDefaults
    private static let key = "failures of edits"

    /// Those of `UIApplication`, which asks for time in the background and gives it back.
    private let beginTask: (String, @escaping @MainActor @Sendable () -> Void) -> UIBackgroundTaskIdentifier
    private let endTask: (UIBackgroundTaskIdentifier) -> Void

    init(
        defaults: UserDefaults = .standard,
        beginTask: @escaping (String, @escaping @MainActor @Sendable () -> Void)
            -> UIBackgroundTaskIdentifier = {
                UIApplication.shared.beginBackgroundTask(withName: $0, expirationHandler: $1)
            },
        endTask: @escaping (UIBackgroundTaskIdentifier) -> Void = {
            UIApplication.shared.endBackgroundTask($0)
        }
    ) {
        self.defaults = defaults
        (self.beginTask, self.endTask) = (beginTask, endTask)
        failures = defaults.data(forKey: Self.key)
            .flatMap { try? JSONDecoder().decode([WriteProblem].self, from: $0) } ?? []
    }

    /// Keeps what the next run of the app shows if this one ends before the user has dismissed it: the
    /// failures, and that writes were going on.
    private func save() {
        let unfinished = running.values.sorted().map {
            WriteProblem(
                title: $0,
                message: "The app ended while this was going on, so check whether it was done (app-ended)")
        }
        defaults.set(try? JSONEncoder().encode(failures + unfinished), forKey: Self.key)
    }

    /// What the user is told that the writes wait for.
    var wait: LogStore.Wait? { [.largeChange, .otherChanges].first { waits[$0, default: 0] > 0 } }

    /// For `LogStore.Options.onNotice`.
    nonisolated func receive(_ notice: LogStore.Notice) {
        Task { @MainActor in
            switch notice {
            case .waits(let what): waits[what, default: 0] += 1
            case .waitEnded(let what): waits[what, default: 0] -= 1
            case .changeIsLarge: hasLargeChange = true
            }
        }
    }

    func dismissLargeChange() { hasLargeChange = false }

    func dismissFailures() { failures = [] }

    /// Runs a write. In the background, iOS lets the app go on until it is written: an app that is
    /// suspended before that can be ended, and the edit would be lost.
    /// - Parameter title: that of its failure.
    func run(as title: String, _ write: @escaping @MainActor () async throws -> Void) {
        var time = UIBackgroundTaskIdentifier.invalid
        func end() {
            if time != .invalid { endTask(time) }
            time = .invalid
        }
        time = beginTask("Write an edit") { end() }
        let id = UUID()
        running[id] = title
        Task {
            do {
                try await write()
            } catch {
                failures.append(WriteProblem(title: title, message: describe(error)))
            }
            running[id] = nil
            end()
        }
    }
}

/// A write that the graph refused or that failed, shown until dismissed.
struct WriteProblem: Codable, Equatable {
    let title: String
    let message: String
}

struct WriteNoticesView: View {
    let notices: WriteNotices

    var body: some View {
        VStack(spacing: 8) {
            if let wait = notices.wait {
                // An edit or the opening of a graph waits, for another program or for the app's own
                // sync. Only edits are lost with the app, also if iOS ends it in the background.
                notice(
                    (wait == .largeChange
                        ? "A lot is being written to the graph, which can take minutes. "
                        : "Other changes to the graph are being written. ")
                        + "Keep the app open until this message is gone, or your latest edits may be lost."
                )
            }
            if !notices.failures.isEmpty {
                notice(
                    notices.failures.map { "\($0.title): \($0.message)" }.joined(separator: "\n"),
                    button: "OK", action: notices.dismissFailures
                )
            }
            if notices.hasLargeChange {
                notice(
                    "This change takes more than 64 MB to sync (large-change).",
                    button: "OK", action: notices.dismissLargeChange
                )
            }
        }
        .padding(.horizontal)
    }

    private func notice(
        _ text: String, button: String? = nil, action: @escaping () -> Void = {}
    ) -> some View {
        HStack {
            Text(text).font(.callout)
            Spacer()
            if let button { Button(button, action: action) }
        }
        .padding(12)
        .background(.regularMaterial, in: .rect(cornerRadius: 12))
    }
}
