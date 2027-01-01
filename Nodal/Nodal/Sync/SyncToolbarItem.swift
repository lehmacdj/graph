//
//  SyncToolbarItem.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/26/26.
//

import GraphLogStore
import GraphSync
import SwiftUI
import SyncService

/// How the open graph syncs, as one symbol in the toolbar of every screen of it, which shows the
/// details (docs/storage-sync/commands-and-configuration.md, Settings in the app).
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
        case nil: state.missing == 0 && state.activity.held == nil ? .upToDate : .waits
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
        SyncIndicator(status.state, problems: problems, isReadable: readingProblem == nil)
    }

    /// Why the graph, or how it syncs, can't be read.
    var readingProblem: String? { openingProblem ?? status.problem.map(adapted) }

    /// What goes on, or what is in its way.
    var statusLine: String {
        if openingProblem != nil { return "The graph can't be opened" }
        if status.problem != nil { return "Can't read the sync status" }
        return status.state?.line(problems) ?? "Reading the sync status"
    }
}

extension EngineActivity {
    struct Row: Identifiable, Equatable {
        var id: String
        var title: String
        /// Such as "120 of 800 MB".
        var progress: String
    }

    /// The files on their way: how many, and each of the large ones.
    /// - Parameter names: by hash. A file can have none.
    func rows(names: [String: String]) -> [Row] {
        let waiting = waiting.map {
            Row(
                id: "Waiting",
                title: waitingForPower == nil ? "Waiting for Wi-Fi"
                    : waitingForWiFi == nil ? "Waiting in Low Power Mode" : "Waiting for Wi-Fi, in Low Power Mode",
                progress: "\($0) file\($0 == 1 ? "" : "s")")
        }
        return [("Sending", sending), ("Receiving", receiving)].flatMap { verb, files -> [Row] in
            guard let files else { return [] }
            let large = files.large.map {
                Row(id: verb + $0.hash, title: "\(verb) \(names[$0.hash] ?? "a file")", progress: $0.size.shown)
            }
            if files.all == 1, !large.isEmpty { return large }
            return [Row(id: verb, title: "\(verb) files", progress: "\(files.done) of \(files.all)")] + large
        } + [waiting].compactMap(\.self)
    }
}

/// Large files that wait for Wi-Fi before they are sent, which the user can send anyway.
struct LargeFilesSection: View {
    let settings: SyncSettings

    var body: some View {
        if let held = settings.status.state?.activity.held {
            Section {
                Button("Send over mobile data (\(held.shownSize))") { settings.sendLargeFiles() }
            } footer: {
                VStack(alignment: .leading, spacing: 8) {
                    Text("""
                        Files above 20 MB are sent only on Wi-Fi, together with the changes that name them. \
                        \(EngineActivity.Held.whatAnImportDoes) \(EngineActivity.whatIsMobileData) Large files \
                        that you add later wait again.
                        """)
                    if let problem = settings.sendingProblem {
                        Text(problem).foregroundStyle(.red).textSelection(.enabled)
                    }
                }
            }
        }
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
            if settings.openingProblem == nil,
                let awaited = settings.status.state?.whatIsAwaited(advice: .app) {
                Text(awaited).font(.callout).foregroundStyle(.secondary)
            }
            if let problem = settings.readingProblem {
                Text(problem).foregroundStyle(.red).textSelection(.enabled)
            }
            ForEach(Array(settings.problems.enumerated()), id: \.offset) { _, problem in
                Text(problem.sentence).foregroundStyle(problem.color).textSelection(.enabled)
            }
            .font(.callout)
            #if !targetEnvironment(macCatalyst)
            BackgroundRefreshNote(state: settings.status.state)
            #endif
            if let activity = settings.status.state?.activity {
                let rows = activity.rows(names: settings.fileNames)
                if !rows.isEmpty {
                    Section {
                        ForEach(rows) { LabeledContent($0.title, value: $0.progress) }
                    } header: {
                        Text("Now")
                    } footer: {
                        if activity.waitingForWiFi != nil { Text(EngineActivity.whatIsMobileData) }
                    }
                }
            }
            LargeFilesSection(settings: settings)
            Section {
                if let lastLook = settings.status.state?.lastLook {
                    TimelineView(.everyMinute) { _ in
                        LabeledContent("Last looked", value: GraphSyncState.ago(lastLook))
                    }
                }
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
            if let status = settings.details.loaded?.status {
                let others = status.devices.filter { !$0.isOwn && $0.record.retired == nil }
                if !others.isEmpty {
                    Section("Other devices") {
                        ForEach(others, id: \.record.device) { device in
                            TimelineView(.everyMinute) { _ in Text(GraphStatus.line(of: device, status)) }
                        }
                    }
                }
            }
            Button("Sync settings", systemImage: "gearshape", action: showSettings)
        }
        .onChange(of: settings.status.revision, initial: true) { settings.load() }
        .task(id: settings.largeFiles) { await settings.nameFiles() }
        .onDisappear { settings.stopLooking() }
        .frame(idealWidth: 380, idealHeight: 440)
        .presentationDetents([.medium, .large])
        .presentationDragIndicator(.visible)
    }
}
