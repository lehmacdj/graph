//
//  SyncStatusBar.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/26/26.
//

import GraphSync
import SwiftUI

/// How far the open graph is synced, below every screen of it. For a graph that only this device
/// has, only that it is incomplete (docs/storage-sync-next/commands-and-configuration.md, Settings in the app).
struct SyncStatusBar: View {
    let settings: SyncSettings
    let showSettings: () -> Void
    @Environment(\.scenePhase) private var scenePhase

    private var status: GraphSyncStatus { settings.status }

    var body: some View {
        let problems = settings.problems
        VStack(spacing: 0) {
            if status.state?.summary() != nil || !problems.isEmpty || status.problem != nil {
                Divider()
                Button(action: showSettings) { label }
                    .buttonStyle(.plain)
                    .accessibilityHint("Shows the sync settings")
            }
        }
        .onChange(of: scenePhase) { status.isInBackground = scenePhase == .background }
    }

    private var label: some View {
        // it says how long ago the last sync was, and what has failed for a day isn't passing
        TimelineView(.everyMinute) { _ in
            let problem = GraphSyncState.first(of: settings.problems)
            let summary = status.state?.summary()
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
