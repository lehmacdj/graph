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
    private(set) var failures: [WriteProblem] = []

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
        let application = UIApplication.shared
        var time = UIBackgroundTaskIdentifier.invalid
        func end() {
            if time != .invalid { application.endBackgroundTask(time) }
            time = .invalid
        }
        time = application.beginBackgroundTask(withName: "Write an edit") { end() }
        Task {
            do {
                try await write()
            } catch {
                failures.append(WriteProblem(title: title, message: describe(error)))
            }
            end()
        }
    }
}

/// A write that the graph refused or that failed, shown until dismissed.
struct WriteProblem {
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
