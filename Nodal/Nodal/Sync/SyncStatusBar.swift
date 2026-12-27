//
//  SyncStatusBar.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/26/26.
//

import GraphLogStore
import GraphSync
import SwiftUI
import SyncService

extension SyncAdvice {
    /// What a user of this app can do. On a Mac there is `ge`.
    static var here: SyncAdvice {
        #if targetEnvironment(macCatalyst)
        .ge
        #else
        .app
        #endif
    }
}

extension SyncProblem {
    /// Red is for what someone has to repair, as with a node's data.
    fileprivate var color: Color { kind == .repair ? .red : .secondary }
    fileprivate var sentence: String { text.prefix(1).uppercased() + text.dropFirst() }
}

/// How far the open graph is synced, below every screen of it. Nothing for a graph that only this
/// device has (docs/storage-sync-next/commands-and-configuration.md, Settings in the app).
struct SyncStatusBar: View {
    let store: LogStore
    @State private var status: GraphSyncStatus
    @State private var showsDetails = false
    @Environment(\.scenePhase) private var scenePhase

    init(store: LogStore, configuration: ConfigurationFile = .app) {
        self.store = store
        _status = State(wrappedValue: GraphSyncStatus(store: store, configuration: configuration))
    }

    var body: some View {
        let problems = status.state?.problems(of: store.directory, advice: .here) ?? []
        VStack(spacing: 0) {
            if status.state?.isSynced == true || !problems.isEmpty || status.problem != nil {
                Divider()
                Button { showsDetails = true } label: { label(problems) }
                    .buttonStyle(.plain)
                    .accessibilityHint("Shows the sync status")
            }
        }
        .onChange(of: scenePhase) { status.isInBackground = scenePhase == .background }
        .sheet(isPresented: $showsDetails) { SyncStatusScreen(store: store, status: status) }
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

/// What `ge sync status` says of a graph.
struct SyncStatusScreen: View {
    let store: LogStore
    let status: GraphSyncStatus
    var configuration = ConfigurationFile.app
    @State private var lines: Loading<[String]> = .loading
    @Environment(\.dismiss) private var dismiss

    var body: some View {
        NavigationStack {
            List {
                let problems = status.state?.problems(of: store.directory, advice: .here) ?? []
                if let problem = status.problem {
                    Text("Can't read the sync status: \(problem)").foregroundStyle(.red)
                }
                if !problems.isEmpty {
                    Section("Problems") {
                        ForEach(Array(problems.enumerated()), id: \.offset) { _, problem in
                            Text(problem.sentence).foregroundStyle(problem.color)
                        }
                    }
                }
                switch lines {
                case .idle, .loading:
                    ProgressView()
                case .loaded(let lines):
                    Section {
                        ForEach(Array(lines.enumerated()), id: \.offset) { _, line in row(line) }
                    }
                case .failed(let error):
                    Text(describe(error)).foregroundStyle(.red)
                }
            }
            .font(.callout)
            .textSelection(.enabled)
            .navigationTitle("Sync status")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .confirmationAction) { Button("Done") { dismiss() } }
            }
        }
        .task(id: status.state) {
            do {
                let path = store.directory.path
                let entry = try configuration.load().graph(directory: path)
                lines = .loaded(try await GraphStatus.lines(of: path, entry, advice: .here)
                    // they are above
                    .filter { !$0.hasPrefix("problem: ") })
            } catch is CancellationError {
            } catch {
                lines = .failed(error)
            }
        }
    }

    /// Such as "engine: running", or a line about a device, which is indented.
    @ViewBuilder private func row(_ line: String) -> some View {
        let parts = line.split(separator: ": ", maxSplits: 1)
        if parts.count == 2 {
            VStack(alignment: .leading, spacing: 2) {
                Text(parts[0].trimmingCharacters(in: .whitespaces)).font(.caption).foregroundStyle(.secondary)
                Text(parts[1])
            }
            .padding(.leading, line.hasPrefix(" ") ? 16 : 0)
        } else {
            Text(line.trimmingCharacters(in: .whitespaces))
                .padding(.leading, line.hasPrefix(" ") ? 16 : 0)
        }
    }
}
