//
//  SyncToolbarItem.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/26/26.
//

import GraphSync
import SwiftUI

/// How the open graph syncs, as one symbol in the toolbar of every screen of it, which shows the
/// details (docs/storage-sync-next/commands-and-configuration.md, Settings in the app).
struct SyncToolbarItem: ToolbarContent {
    let settings: SyncSettings
    let showSettings: () -> Void

    var body: some ToolbarContent {
        // beside the back button, since the other side is full
        ToolbarItem(placement: .navigationBarLeading) {
            SyncStatusButton(settings: settings, showSettings: showSettings)
        }
    }
}

/// What the toolbar shows of how a graph syncs. Each has a symbol of its own, so that nobody has to
/// tell them apart by color.
enum SyncIndicator: CaseIterable {
    /// It wasn't read yet.
    case unknown
    case onlyHere
    case upToDate
    case active
    /// It can go on by itself, or the user has stopped it, or knows what the bucket lacks.
    case waits
    case needsHelp

    init(_ state: GraphSyncState?, problems: [SyncProblem], isReadable: Bool = true) {
        guard isReadable else { self = .needsHelp; return }
        guard let state else { self = .unknown; return }
        let problem = GraphSyncState.first(of: problems.filter { !$0.isNews })
        self = switch problem?.kind {
        case .repair: .needsHelp
        case .waits, .notSyncing: .waits
        case nil where state.isRebuilding: .active
        case nil where !state.isSynced: .onlyHere
        case nil where state.work != nil: .active
        case nil: state.missing == 0 ? .upToDate : .waits
        }
    }

    var symbol: String {
        switch self {
        case .unknown: "icloud.dashed"
        case .onlyHere: "icloud"
        case .upToDate: "checkmark.icloud"
        case .active: "arrow.trianglehead.2.clockwise.rotate.90.icloud"
        case .waits: "icloud.slash"
        case .needsHelp: "exclamationmark.icloud"
        }
    }

    var color: Color {
        switch self {
        case .needsHelp: .red
        case .unknown, .waits: .secondary
        case .onlyHere, .upToDate, .active: .primary
        }
    }
}

extension SyncSettings {
    var indicator: SyncIndicator {
        SyncIndicator(status.state, problems: problems, isReadable: status.problem == nil)
    }

    /// What goes on, or what is in its way.
    var statusLine: String {
        if status.problem != nil { return "Can't read the sync status" }
        return status.state?.line(problems) ?? "Reading the sync status"
    }
}

private struct SyncStatusButton: View {
    let settings: SyncSettings
    let showSettings: () -> Void
    @State private var showsDetails = false
    /// Two can't be on the screen at once, so the settings wait until the details are gone.
    @State private var showsSettingsNext = false

    var body: some View {
        Button {
            if settings.indicator == .onlyHere { showSettings() } else { showsDetails = true }
        } label: {
            // the line says how long ago something was, and what has failed for a day isn't passing
            TimelineView(.everyMinute) { _ in
                let indicator = settings.indicator
                Image(systemName: indicator.symbol)
                    .foregroundStyle(indicator.color)
                    .accessibilityLabel("Sync: \(settings.statusLine)")
            }
        }
        .accessibilityHint(settings.indicator == .onlyHere ? "Shows the sync settings" : "Shows details")
        .popover(isPresented: $showsDetails) {
            SyncDetails(settings: settings) {
                showsSettingsNext = true
                showsDetails = false
            }
            .onDisappear {
                if showsSettingsNext { showSettings() }
                showsSettingsNext = false
            }
        }
    }
}

/// What the symbol stands for: a popover, or a sheet where there is no room for one.
private struct SyncDetails: View {
    let settings: SyncSettings
    let showSettings: () -> Void

    var body: some View {
        Form {
            TimelineView(.everyMinute) { _ in
                Label {
                    Text(settings.statusLine)
                } icon: {
                    Image(systemName: settings.indicator.symbol).foregroundStyle(settings.indicator.color)
                }
                .font(.headline)
            }
            if let problem = settings.status.problem {
                Text(settings.adapted(problem)).foregroundStyle(.red).textSelection(.enabled)
            }
            ForEach(Array(settings.problems.enumerated()), id: \.offset) { _, problem in
                Text(problem.sentence).foregroundStyle(problem.color).textSelection(.enabled)
            }
            .font(.callout)
            Section {
                Button {
                    settings.lookNow()
                } label: {
                    HStack {
                        Label("Look now", systemImage: "arrow.clockwise")
                        if settings.isLooking {
                            Spacer()
                            ProgressView()
                        }
                    }
                }
                .disabled(settings.isLooking)
            } footer: {
                if let problem = settings.lookProblem {
                    Text(problem).foregroundStyle(.red).textSelection(.enabled)
                }
            }
            Button("Sync settings", systemImage: "gearshape", action: showSettings)
        }
        .onDisappear { settings.stopLooking() }
        .frame(idealWidth: 380, idealHeight: 320)
        .presentationDetents([.medium, .large])
        .presentationDragIndicator(.visible)
    }
}
