//
//  WriteNotices.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/23/26.
//

import GraphLogStore
import SwiftUI

/// What the user is told of writes that go on, over any screen
/// (docs/storage-sync-next/writing-and-applying-changes.md, Long transactions).
@MainActor
@Observable
final class WriteNotices {
    static let shared = WriteNotices()

    /// How many writes wait for another program's large change.
    private var waiting = 0
    private(set) var hasLargeChange = false
    /// The writes of ``perform(_:reportingTo:as:)`` that run.
    private var writes: [UUID: Task<Void, Never>] = [:]

    var isWaiting: Bool { waiting > 0 }
    /// Opening a graph can wait too, and can't be interrupted.
    var canStopWaiting: Bool { !writes.isEmpty }

    /// For `LogStore.Options.onNotice`.
    nonisolated func receive(_ notice: LogStore.Notice) {
        Task { @MainActor in
            switch notice {
            case .waitsForLargeChange: waiting += 1
            case .waitEnded: waiting -= 1
            case .changeIsLarge: hasLargeChange = true
            }
        }
    }

    func dismissLargeChange() { hasLargeChange = false }

    /// Runs a write that ``stopWaiting()`` can interrupt.
    func run(_ write: @escaping @MainActor () async -> Void) {
        let id = UUID()
        writes[id] = Task {
            await write()
            writes[id] = nil
        }
    }

    /// Gives up the writes that wait. Others take no notice of it.
    func stopWaiting() {
        for write in writes.values { write.cancel() }
    }
}

struct WriteNoticesView: View {
    let notices: WriteNotices

    var body: some View {
        VStack(spacing: 8) {
            if notices.isWaiting {
                notice(
                    "Waiting for a large change to the graph to finish being written. This can take minutes.",
                    button: notices.canStopWaiting ? "Cancel the edit" : nil,
                    action: notices.stopWaiting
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

    private func notice(_ text: String, button: String?, action: @escaping () -> Void) -> some View {
        HStack {
            Text(text).font(.callout)
            Spacer()
            if let button { Button(button, action: action) }
        }
        .padding(12)
        .background(.regularMaterial, in: .rect(cornerRadius: 12))
    }
}
