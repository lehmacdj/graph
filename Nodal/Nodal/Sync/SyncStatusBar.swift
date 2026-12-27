//
//  SyncStatusBar.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/26/26.
//

import GraphSync
import SwiftUI

/// How far the open graph is synced, below every screen of it. Nothing for a graph that only this
/// device has (docs/storage-sync-next/commands-and-configuration.md, Settings in the app).
struct SyncStatusBar: View {
    let settings: SyncSettings
    let showSettings: () -> Void
    @Environment(\.scenePhase) private var scenePhase

    private var status: GraphSyncStatus { settings.status }

    var body: some View {
        let problems = settings.problems
        VStack(spacing: 0) {
            if status.state?.isSynced == true || !problems.isEmpty || status.problem != nil {
                Divider()
                Button(action: showSettings) { label(problems) }
                    .buttonStyle(.plain)
                    .accessibilityHint("Shows the sync settings")
            }
        }
        .onChange(of: scenePhase) { status.isInBackground = scenePhase == .background }
    }

    private func label(_ problems: [SyncProblem]) -> some View {
        // it says how long ago the last sync was
        TimelineView(.everyMinute) { _ in
            let problem = GraphSyncState.first(of: problems)
            let summary = status.state.flatMap { $0.isSynced ? $0.summary() : nil }
            if status.problem != nil {
                Text("Can't read the sync status").foregroundStyle(.red)
            } else {
                let short = Text(problem.map { $0.short + (summary == nil ? "" : ". ") } ?? "")
                    .foregroundStyle(problem?.color ?? .secondary)
                Text("\(short)\(Text(summary ?? ""))").foregroundStyle(.secondary)
            }
        }
        .font(.caption)
        .multilineTextAlignment(.center)
        .frame(maxWidth: .infinity)
        .padding(.horizontal)
        .padding(.vertical, 6)
        .background(.bar)
        .contentShape(Rectangle())
    }
}
