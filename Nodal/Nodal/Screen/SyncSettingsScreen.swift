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

/// The fields of a ``SyncSettings``: where a graph syncs.
struct RemoteFields: View {
    @Binding var settings: SyncSettings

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
    }
}

/// The object storage credentials: one set on this device for every graph, in the Keychain item that
/// the app and the sync service share (docs/storage-sync.md, Credentials).
struct CredentialFields: View {
    @Binding var accessKeyID: String
    @Binding var secretAccessKey: String
    /// The access key id of the credentials already saved, if any.
    let savedAccessKeyID: String?

    var body: some View {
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
                Text("Not set: enter the access key id and secret of your bucket.")
            }
        }
    }
}

/// Both, for joining a graph.
struct ObjectStorageFields: View {
    @Binding var settings: SyncSettings
    @Binding var accessKeyID: String
    @Binding var secretAccessKey: String
    let savedAccessKeyID: String?

    var body: some View {
        RemoteFields(settings: $settings)
        CredentialFields(accessKeyID: $accessKeyID, secretAccessKey: $secretAccessKey, savedAccessKeyID: savedAccessKeyID)
    }
}

extension CredentialStore {
    /// Saves new credentials if both fields are filled in; whether it did.
    @discardableResult
    func saveIfEntered(accessKeyID: String, secretAccessKey: String) throws -> Bool {
        guard let credentials = enteredCredentials(accessKeyID: accessKeyID, secretAccessKey: secretAccessKey) else {
            return false
        }
        try save(credentials)
        return true
    }
}

/// The credentials in the fields, if both are filled in.
func enteredCredentials(accessKeyID: String, secretAccessKey: String) -> S3Credentials? {
    let id = accessKeyID.trimmingCharacters(in: .whitespacesAndNewlines)
    guard !id.isEmpty, !secretAccessKey.isEmpty else { return nil }
    return S3Credentials(accessKeyID: id, secretAccessKey: secretAccessKey)
}

/// What a recovery printed, for the Recovery section.
@MainActor
@Observable
final class RecoveryLog {
    var lines: [String] = []
    /// The graph id a re-seed gave the graph, once it may be given out.
    var newGraphID: String?

    nonisolated func append(_ line: String) {
        Task { @MainActor in self.lines.append(line) }
    }
}

/// A recovery the user asked for, waiting for confirmation.
enum RecoveryRequest: Identifiable {
    case rebuild
    case reseed
    case join(GraphID)

    var id: String {
        switch self {
        case .rebuild: "rebuild"
        case .reseed: "reseed"
        case .join(let graph): "join \(graph.hex)"
        }
    }

    var title: String {
        switch self {
        case .rebuild: "Rebuild from the remote"
        case .reseed: "Re-seed a lost remote"
        case .join: "Join a re-seeded remote"
        }
    }

    var explanation: String {
        switch self {
        case .rebuild:
            "Downloads the whole graph again from object storage. Changes on this device that aren't uploaded are kept."
        case .reseed:
            "Uploads this graph under a new graph id, to the object storage above, for a remote that was lost. History before now is not kept, and every other device must then join the new id."
        case .join(let graph):
            "Merges this graph into graph \(graph.hex) in the object storage above. Facts only this device has are kept; data that differs is reported. It can't be undone."
        }
    }
}

/// A graph's sync settings and state, the same screen on iOS and on a Mac. On iOS the app syncs its
/// own graphs; on a Mac the sync service (`graph-syncd`) does, and the settings are its configuration.
struct SyncSettingsScreen: View {
    let session: GraphSession

    @Environment(\.dismiss) private var dismiss

    @State private var status: GraphSyncStatus?
    @State private var settings = SyncSettings()
    /// On a Mac, the graph's entry in the service's configuration.
    @State private var entry: GraphConfiguration?
    @State private var accessKeyID = ""
    @State private var secretAccessKey = ""
    @State private var savedAccessKeyID: String?
    @State private var problem: String?
    @State private var working = false
    @State private var joinGraphID = ""
    @State private var request: RecoveryRequest?
    @State private var recovery = RecoveryLog()

    private var onMac: Bool {
        #if targetEnvironment(macCatalyst)
        true
        #else
        false
        #endif
    }

    var body: some View {
        NavigationStack {
            Form {
                graphSection
                RemoteFields(settings: $settings)
                CredentialFields(
                    accessKeyID: $accessKeyID,
                    secretAccessKey: $secretAccessKey,
                    savedAccessKeyID: savedAccessKeyID
                )
                actionsSection
                #if targetEnvironment(macCatalyst)
                serviceSection
                #endif
                statusSection
                recoverySection
            }
            .navigationTitle("Sync")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .confirmationAction) {
                    Button("Done") { dismiss() }
                }
            }
            .disabled(working)
            .confirmationDialog(
                request?.title ?? "",
                isPresented: Binding(get: { request != nil }, set: { if !$0 { request = nil } }),
                titleVisibility: .visible,
                presenting: request
            ) { request in
                Button(request.title, role: .destructive) {
                    perform { try await recover(request) }
                }
            } message: { request in
                Text(request.explanation)
            }
        }
        .task {
            loadSettings()
            savedAccessKeyID = try? KeychainCredentialStore.shared.accessKeyID()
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

    private func loadSettings() {
        if onMac {
            entry = try? ServiceConfiguration.load(from: SyncSetupContext.configURL)
                .graph(directory: settings.configuration(forGraph: session.directory).directory)
            settings = entry.map(SyncSettings.init) ?? SyncSettings()
        } else {
            settings = session.settings ?? SyncSettings()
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
            if onMac {
                LabeledContent("Folder") {
                    Text(session.directory.path)
                        .textSelection(.enabled)
                }
                if entry?.paused == true {
                    Text("Paused by a recovery that didn't finish; save the settings to resume.")
                        .foregroundStyle(.red)
                }
            }
            if let problem {
                Text(problem)
                    .foregroundStyle(.red)
                    .textSelection(.enabled)
            }
        }
    }

    /// Whether the graph syncs from this device: on a Mac, whether the service has it configured.
    private var syncs: Bool {
        onMac ? entry != nil && status?.mode == .synced : status?.mode == .synced
    }

    @ViewBuilder
    private var actionsSection: some View {
        Section {
            Button(syncs ? "Save settings" : "Enable sync") {
                perform { try await save() }
            }
            .disabled(!settings.isComplete)
            if syncs, !onMac {
                Button("Sync now") {
                    perform { await session.syncOnce() }
                }
                .disabled(session.engine == nil)
            }
            if onMac, entry != nil {
                Button("Stop syncing", role: .destructive) {
                    perform {
                        try SyncSetup(context: SyncSetupContext.quiet).remove(session.directory.path)
                        loadSettings()
                    }
                }
            }
        } footer: {
            if !syncs {
                Text("Enabling sync uploads this graph to the bucket. It can't be undone.")
            } else if let engineProblem = session.engineProblem {
                Text("Not syncing: \(engineProblem)")
            }
        }
    }

    /// Saves the credentials if entered, then the settings: on iOS in the user defaults (restarting
    /// the engine, which keeps the remote it started with), on a Mac as the graph's entry in the
    /// service's configuration, which also switches a local graph to synced and resumes a paused one.
    private func save() async throws {
        let credentials = enteredCredentials(accessKeyID: accessKeyID, secretAccessKey: secretAccessKey)
        if onMac {
            let setup = SyncSetup(context: SyncSetupContext.quiet)
            if let credentials {
                try setup.storeCredentials(credentials)
            }
            try await setup.add(session.directory.path, remote: settings.remoteOptions)
            loadSettings()
        } else {
            if let credentials {
                try KeychainCredentialStore.shared.save(credentials)
            }
            try session.saveSettings(settings)
            if status?.mode == .local {
                try await session.store.enableSync()
            }
            await session.stopEngine()
            await session.startEngine()
        }
        if let credentials {
            savedAccessKeyID = credentials.accessKeyID
            accessKeyID = ""
            secretAccessKey = ""
        }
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

    @ViewBuilder
    private var serviceSection: some View {
        Section {
            LabeledContent("graph-syncd", value: (status?.engineRunning ?? false) ? "Syncing this graph" : "Not syncing this graph")
            LabeledContent("Sync service", value: agentStatus)
            if SyncServiceAgent.service.status == .enabled || SyncServiceAgent.service.status == .requiresApproval {
                Button("Turn off") {
                    perform {
                        defer { agentStatus = SyncServiceAgent.statusDescription }
                        try await SyncServiceAgent.turnOff()
                    }
                }
            } else {
                Button("Turn on") {
                    perform {
                        defer { agentStatus = SyncServiceAgent.statusDescription }
                        try SyncServiceAgent.turnOn()
                    }
                }
            }
        } header: {
            Text("Sync service")
        } footer: {
            Text("On a Mac the app never syncs itself: the sync service, which comes with the app, syncs the graphs in its configuration. ge sync runs it from a terminal.")
        }
    }
    #endif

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

    // MARK: Recovery

    @ViewBuilder
    private var recoverySection: some View {
        if syncs {
            Section {
                Button("Rebuild from the remote") { request = .rebuild }
                Button("Re-seed a lost remote") { request = .reseed }
                    .disabled(!settings.isComplete)
                TextField("Graph id of the re-seeded remote", text: $joinGraphID)
                    .font(.body.monospaced())
                    .textInputAutocapitalization(.never)
                    .autocorrectionDisabled()
                Button("Join a re-seeded remote") {
                    if let graph = GraphID(hex: joinGraphID.trimmingCharacters(in: .whitespaces).lowercased()) {
                        request = .join(graph)
                    } else {
                        problem = "\"\(joinGraphID)\" isn't a graph id: it has 32 hexadecimal digits"
                    }
                }
                .disabled(joinGraphID.isEmpty)
                ForEach(Array(recovery.lines.enumerated()), id: \.offset) { _, line in
                    Text(line)
                        .font(.caption)
                        .textSelection(.enabled)
                }
                if let newGraphID = recovery.newGraphID {
                    LabeledContent("New graph id") {
                        Text(newGraphID)
                            .font(.caption.monospaced())
                            .textSelection(.enabled)
                    }
                    Button("Copy the new graph id") {
                        UIPasteboard.general.string = newGraphID
                    }
                }
            } header: {
                Text("Recovery")
            } footer: {
                Text("Re-seeding and joining use the object storage above; each asks for confirmation first.")
            }
        }
    }

    /// Runs a recovery and waits for its outcome: on a Mac through the sync service (as `ge sync`
    /// does), on iOS with this app's engine.
    private func recover(_ request: RecoveryRequest) async throws {
        recovery.lines = []
        recovery.newGraphID = nil
        let directory = session.directory
        let remote = settings.configuration(forGraph: directory)
        defer { Task { await session.reopen() } }
        if onMac {
            let log = recovery
            var context = SyncSetupContext.quiet
            context.output = { log.append($0) }
            let setup = SyncSetup(context: context)
            switch request {
            case .rebuild:
                _ = try await setup.rebuild(directory.path)
            case .reseed:
                let changed = entry.map { SyncSettings($0) != settings } ?? true
                _ = try await setup.reseed(directory.path, remote: changed ? settings.remoteOptions : nil)
                let store = try await GraphStore.open(at: directory, readOnly: true)
                if try await store.uploadedSeq() == store.lastOwnSeq() {
                    recovery.newGraphID = store.graphID.hex
                }
            case .join(let graph):
                _ = try await setup.join(directory.path, graph: graph, remote: settings.remoteOptions, merge: true)
            }
            loadSettings()
        } else {
            let step: Recovery.Step
            switch request {
            case .rebuild: step = .rebuild
            case .reseed: step = .reseed(remote)
            case .join(let graph): step = .join(graph, remote)
            }
            let log = recovery
            let (outcome, finished) = try await session.recover(step) { log.append($0) }
            if !finished {
                log.append("The sync engine isn't running; the work finishes when it runs.")
            } else if case .reseed = request {
                recovery.newGraphID = outcome.graphID.hex
            } else {
                log.append("Done.")
            }
            settings = session.settings ?? settings
        }
    }
}

/// The service's configuration and credentials as the Mac app uses them.
enum SyncSetupContext {
    /// Without output: the app shows what it needs itself.
    static var quiet: ServiceContext {
        var context = ServiceContext.system(programName: "Nodal")
        context.output = { _ in }
        context.errorOutput = { line in logWarn(line) }
        context.interactive = false
        return context
    }

    static var configURL: URL { quiet.configURL }
}
