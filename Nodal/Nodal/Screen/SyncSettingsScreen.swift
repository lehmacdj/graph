//
//  SyncSettingsScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/21/26.
//

import GraphStore
import GraphSync
import SwiftUI
import SyncService

/// Fields of a ``SyncSettings`` and of the object storage credentials.
struct ObjectStorageFields: View {
    @Binding var settings: SyncSettings
    @Binding var accessKeyID: String
    @Binding var secretAccessKey: String
    /// The access key id of the credentials already saved, if any.
    let savedAccessKeyID: String?

    var body: some View {
        Section {
            TextField("Endpoint", text: $settings.endpoint, prompt: Text("https://<account>.r2.cloudflarestorage.com"))
                .keyboardType(.URL)
                .textInputAutocapitalization(.never)
                .autocorrectionDisabled()
            TextField("Bucket", text: $settings.bucket)
                .textInputAutocapitalization(.never)
                .autocorrectionDisabled()
            TextField("Region", text: $settings.region, prompt: Text("auto"))
                .textInputAutocapitalization(.never)
                .autocorrectionDisabled()
            TextField("Prefix", text: $settings.prefix, prompt: Text("graphs"))
                .textInputAutocapitalization(.never)
                .autocorrectionDisabled()
        } header: {
            Text("Object storage")
        } footer: {
            Text("Objects are stored under <prefix>/<graph id>/ in the bucket.")
        }
        Section {
            TextField("Access key id", text: $accessKeyID)
                .textInputAutocapitalization(.never)
                .autocorrectionDisabled()
            SecureField("Secret access key", text: $secretAccessKey)
        } header: {
            Text("Credentials")
        } footer: {
            if let savedAccessKeyID {
                Text("Saved on this device for \(savedAccessKeyID); leave empty to keep them.")
            } else {
                Text("Kept in the Keychain on this device only.")
            }
        }
    }
}

extension CredentialStore {
    /// Saves new credentials if both fields are filled in.
    func saveIfEntered(accessKeyID: String, secretAccessKey: String) throws {
        let id = accessKeyID.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !id.isEmpty, !secretAccessKey.isEmpty else { return }
        try save(S3Credentials(accessKeyID: id, secretAccessKey: secretAccessKey))
    }
}

/// The command that adds a graph to `graph-syncd`'s configuration, to paste into a shell: the paths
/// quoted, the values to fill in as `<placeholders>` (quoted too, so that they are never redirections).
func addGraphCommand(executable: String, directory: String) -> String {
    [
        shellQuoted(executable), "add-graph", shellQuoted(directory),
        "--endpoint", shellQuoted("<url>"), "--bucket", shellQuoted("<bucket>"),
        "--prefix", shellQuoted("<prefix>"),
    ].joined(separator: " ")
}

/// A graph's sync settings and state. On iOS the app syncs its own graphs; on a Mac `graph-syncd`
/// does, and this shows whether it is running.
struct SyncSettingsScreen: View {
    let session: GraphSession

    @Environment(\.dismiss) private var dismiss

    @State private var status: GraphSyncStatus?
    @State private var settings = SyncSettings()
    @State private var accessKeyID = ""
    @State private var secretAccessKey = ""
    @State private var savedAccessKeyID: String?
    @State private var problem: String?
    @State private var working = false

    var body: some View {
        NavigationStack {
            Form {
                graphSection
                if session.runsEngine {
                    ObjectStorageFields(
                        settings: $settings,
                        accessKeyID: $accessKeyID,
                        secretAccessKey: $secretAccessKey,
                        savedAccessKeyID: savedAccessKeyID
                    )
                    actionsSection
                } else {
                    serviceSection
                }
                statusSection
            }
            .navigationTitle("Sync")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .confirmationAction) {
                    Button("Done") { dismiss() }
                }
            }
            .disabled(working)
        }
        .task {
            settings = session.settings ?? SyncSettings()
            savedAccessKeyID = try? KeychainCredentialStore.app.load()?.accessKeyID
            // the status follows the database: the change notification is posted after every commit
            // another process (or this app's engine) may care about, including the engine's progress,
            // which `GraphStore.changes()` doesn't report since it touches no node
            let notifications = DarwinNotification.observe()
            await reloadStatus()
            for await _ in notifications {
                await reloadStatus()
            }
        }
    }

    private func reloadStatus() async {
        status = await session.status()
    }

    @ViewBuilder
    private var graphSection: some View {
        Section("Graph") {
            LabeledContent("Graph id") {
                Text(status?.graphID ?? session.store.graphID.hex)
                    .font(.caption.monospaced())
                    .textSelection(.enabled)
            }
            LabeledContent("Mode", value: status?.mode.map { $0 == .synced ? "Synced" : "Local" } ?? "…")
            #if targetEnvironment(macCatalyst)
            LabeledContent("Folder") {
                Text(session.directory.path)
                    .textSelection(.enabled)
            }
            #endif
            if let problem {
                Text(problem)
                    .foregroundStyle(.red)
            }
        }
    }

    @ViewBuilder
    private var actionsSection: some View {
        Section {
            Button("Save settings") {
                perform { try await save() }
            }
            .disabled(!settings.isComplete)
            if status?.mode == .local {
                Button("Enable sync") {
                    perform {
                        try await save()
                        try await session.store.enableSync()
                        await session.startEngine()
                    }
                }
                .disabled(!settings.isComplete)
            } else if status?.mode == .synced {
                Button("Sync now") {
                    perform { await session.syncOnce() }
                }
                .disabled(session.engine == nil)
            }
        } footer: {
            if status?.mode == .local {
                Text("Enabling sync uploads this graph to the bucket. It can't be undone.")
            } else if let engineProblem = session.engineProblem {
                Text("Not syncing: \(engineProblem)")
            }
        }
    }

    private func save() async throws {
        try settings.save(forGraph: session.directory)
        try KeychainCredentialStore.app.saveIfEntered(accessKeyID: accessKeyID, secretAccessKey: secretAccessKey)
        if !accessKeyID.isEmpty, !secretAccessKey.isEmpty {
            savedAccessKeyID = accessKeyID
            accessKeyID = ""
            secretAccessKey = ""
        }
        // a running engine keeps the remote it started with
        await session.stopEngine()
        await session.startEngine()
    }

    private func perform(_ action: @escaping @MainActor () async throws -> Void) {
        working = true
        problem = nil
        Task {
            defer { working = false }
            do {
                try await action()
            } catch {
                logError(error)
                problem = describe(error)
            }
            await reloadStatus()
        }
    }

    #if targetEnvironment(macCatalyst)
    @State private var agentStatus = SyncServiceAgent.statusDescription
    #endif

    @ViewBuilder
    private var serviceSection: some View {
        Section {
            LabeledContent("graph-syncd", value: (status?.engineRunning ?? false) ? "Running" : "Not running")
            #if targetEnvironment(macCatalyst)
            LabeledContent("Launch agent", value: agentStatus)
            if !SyncServiceAgent.isInstalledStandalone && SyncServiceAgent.service.status != .enabled {
                Button("Register graph-syncd") {
                    perform {
                        defer { agentStatus = SyncServiceAgent.statusDescription }
                        try SyncServiceAgent.register()
                    }
                }
            }
            #endif
        } header: {
            Text("Sync service")
        } footer: {
            #if targetEnvironment(macCatalyst)
            Text("""
                On a Mac the app never syncs itself: graph-syncd does, for the graphs in its \
                configuration. To sync this graph, run
                \(addGraphCommand(executable: SyncServiceAgent.executable.path, directory: session.directory.path))
                with your values for the placeholders, and set the credentials with set-credentials.
                """)
            .textSelection(.enabled)
            #else
            Text("Another process syncs this graph.")
            #endif
        }
    }

    @ViewBuilder
    private var statusSection: some View {
        if let status, status.mode == .synced {
            Section("Status") {
                if session.runsEngine {
                    LabeledContent("Engine", value: status.engineRunning ? (session.engine != nil ? "Running" : "Running in another process") : "Not running")
                }
                if let pending = status.pendingOperations {
                    LabeledContent("Changes not uploaded", value: "\(pending)")
                }
                if let deferred = status.deferred, deferred.count > 0 {
                    LabeledContent("Deferred operations", value: "\(deferred.count)")
                    ForEach(deferred.reasons.sorted(by: { precedesInCodePointOrder($0.key, $1.key) }), id: \.key) { reason, count in
                        LabeledContent(reason, value: "\(count)")
                            .font(.caption)
                    }
                    if let skew = deferred.maxSkew {
                        LabeledContent("Largest clock skew", value: Duration.milliseconds(Int64(clamping: skew)).formatted())
                    }
                }
                if let invalid = status.invalidOperations, invalid > 0 {
                    LabeledContent("Invalid operations", value: "\(invalid)")
                }
                if let offset = status.clockOffsetMilliseconds {
                    LabeledContent("Clock offset", value: Duration.milliseconds(offset).formatted())
                        .foregroundStyle(status.clockSkewWarning ? .red : .primary)
                }
                if let maintenance = status.maintenance {
                    LabeledContent("Maintenance", value: maintenance.rawValue)
                }
                if let upgradeNeeded = status.upgradeNeeded {
                    LabeledContent("Upgrade needed", value: upgradeNeeded)
                        .foregroundStyle(.red)
                }
                if let stopped = status.stopped {
                    LabeledContent("Stopped", value: stopped)
                        .foregroundStyle(.red)
                }
                if let lastError = status.lastError {
                    VStack(alignment: .leading) {
                        Text("Last error")
                        Text(lastError)
                            .font(.caption)
                            .foregroundStyle(.secondary)
                            .textSelection(.enabled)
                    }
                }
                if let readError = status.readError {
                    Text(readError)
                        .foregroundStyle(.red)
                }
            }
            if !status.notices.isEmpty {
                Section("Notices") {
                    ForEach(Array(status.notices.enumerated()), id: \.offset) { _, notice in
                        Text(notice)
                            .font(.caption)
                            .textSelection(.enabled)
                    }
                    Button("Dismiss") {
                        perform { try await session.store.dismissNotices() }
                    }
                }
            }
        }
    }
}
