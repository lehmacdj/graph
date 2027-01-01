//
//  SyncScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import GraphLogStore
import GraphStore
import GraphSync
import SwiftUI
import SyncService

extension SyncProblem {
    /// Red is for what someone has to repair, as with a node's data.
    var color: Color { kind == .repair ? .red : .secondary }
    var sentence: String { text.prefix(1).uppercased() + text.dropFirst() }
}

/// The sync settings of a graph (docs/storage-sync/commands-and-configuration.md, Settings in the
/// app). Each section reads ``SyncSettings/details``, and its buttons begin a ``SyncAction``.
struct SyncScreen: View {
    @Bindable var settings: SyncSettings
    @State private var showsKeyCode = false
    /// The key code that is entered for a graph without its key.
    @State private var enteredCode = ""
    @State private var enteredCredentials = CredentialsEntry()
    @Environment(\.dismiss) private var dismiss

    var body: some View {
        NavigationStack {
            Form {
                switch settings.details {
                case .idle, .loading:
                    ProgressView().frame(maxWidth: .infinity)
                case .loaded(let details):
                    SyncStatusSection(settings: settings, details: details)
                    GraphSection(settings: settings, details: details)
                    if let remote = details.remote {
                        StorageSection(settings: settings, details: details, remote: remote)
                        if remote.needsCredentials {
                            CredentialsSection(
                                settings: settings, details: details, remote: remote, entry: $enteredCredentials)
                        }
                    }
                    #if targetEnvironment(macCatalyst)
                    SyncServiceSection()
                    #endif
                    if details.isSynced {
                        DevicesSection(settings: settings, details: details)
                        LargeFilesSection(settings: settings)
                        FilesSection(settings: settings, details: details)
                        KeysSection(settings: settings, details: details, code: $enteredCode) {
                            showsKeyCode = true
                        }
                    }
                    RecoverySection(settings: settings, isSynced: details.isSynced, details: details)
                    RemovalSection(settings: settings)
                case .failed(let error):
                    Text("Can't read the sync settings: \(settings.adapted(describe(error)))")
                        .foregroundStyle(.red)
                    RecoverySection(
                        settings: settings, isSynced: settings.status.state?.isSynced == true, details: nil)
                    // It says what helps.
                    RemovalSection(settings: settings)
                }
            }
            .navigationTitle("Sync settings")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .confirmationAction) { Button("Done") { dismiss() } }
            }
        }
        .sheet(item: $settings.action) { SyncActionScreen(settings: settings, action: $0) }
        .sheet(isPresented: $showsKeyCode) { KeyCodeScreen(settings: settings) }
        .onChange(of: settings.status.revision, initial: true) { settings.load() }
        .onChange(of: settings.action?.phase) { if settings.action?.phase == .done { enteredCode = "" } }
        // their fields go, or are for another bucket
        .onChange(of: settings.details.loaded?.isKeyNeeded) { enteredCode = "" }
        .onChange(of: settings.details.loaded?.remote) { forgetCredentials() }
        // not in their section, which goes when it is scrolled away
        .onChange(of: settings.isSaving) {
            if !settings.isSaving, settings.savingProblem == nil { enteredCredentials = CredentialsEntry() }
        }
        .clearingSecrets {
            enteredCode = ""
            forgetCredentials()
        }
    }

    private func forgetCredentials() {
        settings.stopSaving()
        enteredCredentials = CredentialsEntry()
    }
}

private struct SyncStatusSection: View {
    let settings: SyncSettings
    let details: SyncSettings.Details

    var body: some View {
        Section("Status") {
            Group {
                // it says how long ago something was
                TimelineView(.everyMinute) { _ in Text(settings.statusLine) }
                if settings.openingProblem == nil,
                    let awaited = settings.status.state?.whatIsAwaited(advice: .app) {
                    Text(awaited).foregroundStyle(.secondary)
                }
                if let problem = settings.readingProblem {
                    Text(problem).foregroundStyle(.red)
                }
                ForEach(Array(settings.problems.enumerated()), id: \.offset) { _, problem in
                    Text(problem.sentence).foregroundStyle(problem.color).textSelection(.enabled)
                }
                #if !targetEnvironment(macCatalyst)
                BackgroundRefreshNote(state: settings.status.state)
                #endif
                let facts = GraphStatus.facts(details.state, details.status)
                ForEach(Array(facts.enumerated()), id: \.offset) { _, fact in row(fact) }
                if settings.problems.contains(where: { $0.code == "sync-notice" }) {
                    Button("Dismiss notices") { settings.dismissNotices() }
                }
            }
            .font(.callout)
        }
    }

    @ViewBuilder private func row(_ fact: GraphStatus.Fact) -> some View {
        if let name = fact.name {
            VStack(alignment: .leading, spacing: 2) {
                Text(name.capitalizedFirst).font(.caption).foregroundStyle(.secondary)
                Text(fact.value)
            }
        } else {
            Text(fact.value.capitalizedFirst)
        }
    }
}

extension String {
    fileprivate var capitalizedFirst: String { prefix(1).uppercased() + dropFirst() }
}

/// A name and a value, which is below the name if there is no space beside it.
private struct ValueRow: View {
    let name: String
    let value: String
    var isCode = false

    var body: some View {
        ViewThatFits(in: .horizontal) {
            LabeledContent(name) { text }
            VStack(alignment: .leading, spacing: 2) {
                Text(name)
                text.foregroundStyle(.secondary)
            }
        }
    }

    private var text: some View {
        Text(value)
            .font(isCode ? .callout.monospaced() : .body)
            // no language, so that no line of an id ends with a hyphen
            .typesettingLanguage(Locale.Language(identifier: "zxx"), isEnabled: isCode)
            .textSelection(.enabled)
    }
}

private struct GraphSection: View {
    let settings: SyncSettings
    let details: SyncSettings.Details

    var body: some View {
        Section {
            ValueRow(name: "Name", value: settings.name)
            ValueRow(name: "Graph id", value: details.state.graph.hex, isCode: true)
            ValueRow(name: "Mode", value: details.isSynced ? "Synced" : "Only on this device")
            if !details.isSynced, details.isStopped {
                // the section of the devices has it otherwise
                Button("Resume") { settings.resume() }
            } else if details.entry == nil
                || (!details.isSynced && details.entry?.graph.origin == nil) {
                NavigationLink("Enable sync") {
                    BucketForm(settings: settings, purpose: .enable, remote: details.remote)
                }
            }
        } header: {
            Text("Graph")
        } footer: {
            if !details.isSynced {
                Text("""
                    Sync keeps this graph the same on several devices, through a bucket of object storage \
                    that you have. Everything is encrypted before it leaves the device.
                    """)
            }
        }
    }
}

private struct StorageSection: View {
    let settings: SyncSettings
    let details: SyncSettings.Details
    let remote: RemoteOptions

    var body: some View {
        Section("Object storage") {
            ValueRow(name: "Endpoint", value: remote.endpoint)
            ValueRow(name: "Bucket", value: remote.bucket)
            ValueRow(name: "Region", value: remote.region)
            ValueRow(name: "Prefix", value: remote.prefix.isEmpty ? "None" : remote.prefix)
            if details.isSynced, details.entry != nil {
                NavigationLink("Change the storage") {
                    BucketForm(settings: settings, purpose: .change, remote: remote)
                }
            }
        }
    }
}

private struct CredentialsSection: View {
    let settings: SyncSettings
    let details: SyncSettings.Details
    let remote: RemoteOptions
    @Binding var entry: CredentialsEntry

    var body: some View {
        Section("Credentials") {
            CredentialsFields(remote: remote, savedID: details.accessKeyID, entry: $entry)
                .disabled(settings.isSaving)
            if let problem = settings.savingProblem ?? details.credentialsProblem {
                Text(settings.adapted(problem)).foregroundStyle(.red)
            }
            HStack {
                Button("Save") { settings.save(entry, for: remote) }
                    .disabled(settings.isSaving || entry.isEmpty(for: remote))
                if settings.isSaving { ProgressView() }
            }
        }
    }
}

private struct DevicesSection: View {
    let settings: SyncSettings
    let details: SyncSettings.Details

    var body: some View {
        let devices = details.status.devices
        let retired = devices.filter { $0.record.retired != nil && !$0.isOwn }
        Section {
            #if !targetEnvironment(macCatalyst)
            DeviceNameField()
            #endif
            ForEach(devices.filter { $0.record.retired == nil || $0.isOwn }, id: \.record.device, content: row)
            if devices.isEmpty { Text("None known yet").foregroundStyle(.secondary) }
            if !retired.isEmpty {
                DisclosureGroup("Retired devices (\(retired.count))") {
                    ForEach(retired, id: \.record.device, content: row)
                }
            }
            if details.isStopped {
                Button("Resume") { settings.resume() }
            } else if details.entry != nil, !details.state.isRetired {
                Button("Pause") { settings.pause() }
            }
            if !details.state.isRetired {
                Button("Retire this device", role: .destructive) { settings.retireThisDevice() }
            }
            if settings.offersRejoining {
                Button("Rejoin as a new device") { settings.rejoin() }
            }
        } header: {
            Text("Devices")
        }
    }

    @ViewBuilder private func row(_ device: SyncStatus.Device) -> some View {
        let text = Text(GraphStatus.line(of: device, details.status))
        if device.isOwn || device.record.retired != nil {
            text
        } else {
            HStack {
                text
                Spacer()
                Button("Retire", role: .destructive) { settings.retire(device) }
                    .buttonStyle(.borderless)
                    .accessibilityLabel("Retire \(device.label)")
            }
        }
    }
}

#if !targetEnvironment(macCatalyst)
/// What other devices call this one. It is the same in all graphs.
private struct DeviceNameField: View {
    @State private var name = DeviceName.chosen ?? ""
    @FocusState private var isFocused: Bool

    var body: some View {
        VStack(alignment: .leading, spacing: 2) {
            Text("Name of this device").font(.caption).foregroundStyle(.secondary)
            TextField(DeviceName.system, text: $name)
                .focused($isFocused)
                .onSubmit { DeviceName.chosen = name }
        }
        .onChange(of: isFocused) { if !isFocused { DeviceName.chosen = name } }
        .onDisappear { DeviceName.chosen = name }
    }
}
#endif

private struct FilesSection: View {
    let settings: SyncSettings
    let details: SyncSettings.Details

    var body: some View {
        Section {
            Toggle(
                "Keep all files on this device",
                isOn: Binding(get: { details.keepsAllFiles }, set: settings.keepAllFiles))
            if let activity = settings.status.state?.activity, activity.waiting != nil {
                // asks as if it was turned on
                Button(activity.waitingForWiFi == nil ? "Load now…" : "Load over mobile data…") {
                    settings.keepAllFiles(true)
                }
            }
        } footer: {
            VStack(alignment: .leading, spacing: 8) {
                Text("""
                    Otherwise the data of a node is downloaded when it is shown first, or if it is larger than \
                    20 MB, when you ask for it there. All files include those of replaced versions, so that a \
                    backup of this device is complete. Turning it off deletes nothing.
                    """)
                Text("""
                    On mobile data, these downloads wait for Wi-Fi. \(EngineActivity.whatIsMobileData) In Low \
                    Power Mode, they wait until it is off or this device is plugged in.
                    """)
                #if !targetEnvironment(macCatalyst)
                Text("Files are downloaded only while this app is open. The screen stays on while they arrive.")
                #endif
            }
        }
    }
}

private struct KeysSection: View {
    let settings: SyncSettings
    let details: SyncSettings.Details
    @Binding var code: String
    let showCode: () -> Void

    var body: some View {
        Section {
            ValueRow(name: "Key id", value: details.state.key?.hex ?? "Not known yet", isCode: details.state.key != nil)
            if details.isKeyNeeded {
                Text("This device needs the key and doesn't have it (key-needed)").foregroundStyle(.red)
                SecretField(title: "Key code", text: $code)
                Button("Use the key code") { settings.enterKeyCode(code) }
                    .disabled(code.allSatisfy(\.isWhitespace))
            } else if details.state.key != nil {
                Button("Show the key code…", action: showCode)
            }
        } header: {
            Text("Keys")
        } footer: {
            if details.isKeyNeeded {
                Text("""
                    The key arrives through iCloud Keychain from a device that syncs the graph. If it doesn't, \
                    enter its key code, which the sync settings show on a device that has the key.

                    If no device has the key any more, and nobody saved its code, nothing can read what is in \
                    the bucket. Then make a new empty graph, enable sync in its settings, and choose “Merge \
                    into another graph” here, with the id of the new graph. Do that on every device that has \
                    this graph, and delete nothing before: what none of them holds is lost with the key.
                    """)
            } else {
                Text("""
                    The key encrypts what this graph has in the bucket. With its code, you can get in again if \
                    every device has lost the key.
                    """)
            }
        }
    }
}

private struct RemovalSection: View {
    let settings: SyncSettings

    var body: some View {
        Section {
            Button("Remove from this device", role: .destructive) { settings.removeFromThisDevice() }
        }
    }
}

private struct RecoverySection: View {
    let settings: SyncSettings
    let isSynced: Bool
    /// Nil if they can't be read, as in a damaged graph, which needs this section most.
    let details: SyncSettings.Details?

    var body: some View {
        Section {
            if isSynced {
                Button("Repair the bucket") { settings.repair() }
            }
            Button("Rebuild this graph") { settings.rebuild() }
            if let details {
                NavigationLink("Merge into another graph") {
                    BucketForm(settings: settings, purpose: .merge, remote: details.remote)
                }
            }
        } header: {
            Text("Recovery")
        } footer: {
            Text("For when something is wrong. Each says what it does before it begins.")
        }
    }
}
