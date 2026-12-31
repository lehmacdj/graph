//
//  BucketForm.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import GraphStore
import GraphSync
import SwiftUI
import SyncService

/// What a user enters as credentials of a bucket, until it is stored.
struct CredentialsEntry {
    var accessKeyID = ""
    var secret = ""

    /// Whether nothing was entered that the bucket asks for. The rest is of a bucket that was entered
    /// before, and its fields don't show any more.
    func isEmpty(for remote: RemoteOptions) -> Bool {
        !remote.needsCredentials || secret.isEmpty && (!remote.asksForAccessKeyID || accessKeyID.isEmpty)
    }

    /// The access key id, if the bucket asks for one.
    func accessKeyID(for remote: RemoteOptions) -> String? { remote.asksForAccessKeyID ? accessKeyID : nil }
}

/// The fields for the credentials of a bucket: the one place that asks for them. Storage of Azure takes
/// only a SAS, which has its id in it.
struct CredentialsFields: View {
    let remote: RemoteOptions
    /// The access key id whose secret is stored.
    let savedID: String?
    @Binding var entry: CredentialsEntry

    /// iCloud Keychain replaces those of the other devices with what is entered here.
    static let sharing = "All your devices with iCloud Keychain use them."

    static func state(_ remote: RemoteOptions, savedID: String?) -> String {
        if let savedID { return "Saved for \(savedID); leave empty to keep them" }
        return remote.asksForAccessKeyID
            ? "Not set: enter the access key id and secret of your bucket"
            : "Not set: enter the shared access signature (SAS) of your container"
    }

    var body: some View {
        Text("\(Self.state(remote, savedID: savedID)). \(Self.sharing)")
            .font(.callout)
            .foregroundStyle(.secondary)
        if remote.asksForAccessKeyID {
            TextField("Access key id", text: $entry.accessKeyID).code()
        }
        SecretField(
            title: remote.asksForAccessKeyID ? "Secret access key" : "Shared access signature (SAS)",
            text: $entry.secret)
    }
}

/// Asks for a secret, such as a key code, with the system's field for passwords: it shows dots, also to
/// programs that read the screen through accessibility, and on a Mac no other program gets the keys that
/// are pressed (docs/storage-sync-next/encryption.md). Nothing else may show or keep the text, so whoever
/// has it clears it when the field goes, and see `clearingSecrets`.
///
/// The system may offer to fill in or to save a password here: Apple documents no way to say that a secure
/// field is for something else.
struct SecretField: View {
    let title: String
    @Binding var text: String

    var body: some View {
        SecureField(title, text: $text).code().privacySensitive()
    }
}

/// Asks for the key code of a graph that is in a bucket, once this device turned out to lack its key.
struct KeyCodeSection: View {
    @Binding var code: String
    let isEntering: FocusState<Bool>.Binding

    var body: some View {
        Section {
            SecretField(title: "Key code", text: $code).focused(isEntering)
        } header: {
            Text("Key code")
        } footer: {
            Text("""
                If the key doesn't arrive, enter its code, which the sync settings show on a device that \
                has the key.
                """)
        }
    }
}

/// See `clearingSecrets`.
private struct SecretClearing: ViewModifier {
    let clear: () -> Void
    @Environment(\.scenePhase) private var scenePhase

    func body(content: Content) -> some View {
        content
            .onChange(of: scenePhase) { if scenePhase == .background { clear() } }
            .onDisappear(perform: clear)
    }
}

extension View {
    /// Forgets the secrets that were entered on a screen when it closes, and when the app goes to the
    /// background. This isn't for a field or a section: they disappear also when they are scrolled away.
    func clearingSecrets(_ clear: @escaping () -> Void) -> some View { modifier(SecretClearing(clear: clear)) }

    /// For a text that isn't one of a language.
    func code() -> some View {
        autocorrectionDisabled().textInputAutocapitalization(.never)
    }
}

/// The fields for a bucket, and for its credentials if it needs some.
struct BucketFields<Footer: View>: View {
    @Binding var remote: RemoteOptions
    @Binding var entry: CredentialsEntry
    /// The access key id whose secret is stored for a bucket.
    let savedID: (RemoteOptions) throws -> String?
    @ViewBuilder let footer: Footer

    var body: some View {
        let entered = remote.cleaned
        let asksForCredentials = entered.needsCredentials && entered.isComplete
        Section {
            field("Endpoint", "https://…", $remote.endpoint).keyboardType(.URL)
            field("Bucket", "Name", $remote.bucket)
            field("Region", "auto", $remote.region)
            field("Prefix", "None", $remote.prefix)
        } header: {
            Text("Object storage")
        } footer: {
            footer
        }
        // their fields go, or are for others
        .onChange(of: [asksForCredentials, entered.asksForAccessKeyID]) { entry = CredentialsEntry() }
        if asksForCredentials {
            Section("Credentials") {
                let saved = Result { try savedID(entered) }
                CredentialsFields(remote: entered, savedID: try? saved.get(), entry: $entry)
                if case .failure(let error) = saved {
                    Text(describe(error)).foregroundStyle(.red)
                }
            }
        }
    }

    private func field(_ name: String, _ prompt: String, _ text: Binding<String>) -> some View {
        VStack(alignment: .leading, spacing: 2) {
            Text(name).font(.caption).foregroundStyle(.secondary)
            TextField(prompt, text: text).code().accessibilityLabel(name)
        }
    }
}

extension RemoteOptions {
    static let empty = RemoteOptions(endpoint: "", bucket: "", prefix: "")

    /// Whether it has what a bucket can't be without.
    var isComplete: Bool { !endpoint.isEmpty && !bucket.isEmpty }

    /// Without the spaces and slashes that come with a copied text.
    var cleaned: RemoteOptions {
        func trimmed(_ text: String) -> String { text.trimmingCharacters(in: .whitespacesAndNewlines) }
        let region = trimmed(region)
        return RemoteOptions(
            endpoint: trimmed(endpoint), bucket: trimmed(bucket),
            prefix: trimmed(prefix).trimmingCharacters(in: CharacterSet(charactersIn: "/")),
            region: region.isEmpty ? "auto" : region)
    }
}

extension GraphID {
    struct Invalid: LocalizedError, CustomStringConvertible {
        var description: String {
            "That isn't the id of a graph, which has 32 digits from 0 to 9 and a to f (invalid-graph-id)"
        }
        var errorDescription: String? { description }
    }

    /// The id that a user has entered.
    init(entered text: String) throws {
        guard let id = GraphID(hex: text.trimmingCharacters(in: .whitespacesAndNewlines)) else {
            throw Invalid()
        }
        self = id
    }
}

/// Asks for a bucket, and for its credentials if there are none, before an action that goes there.
struct BucketForm: View {
    enum Purpose {
        case enable, change, merge

        var title: String {
            switch self {
            case .enable: "Enable sync"
            case .change: "Change the storage"
            case .merge: "Merge into another graph"
            }
        }

        fileprivate var explanation: String {
            switch self {
            case .enable:
                "A graph that isn't in the bucket yet is sent there."
            case .change:
                """
                With another endpoint, bucket or prefix, the graph moves there. This device first looks \
                whether the old bucket has something that it lacks, and asks before it moves.
                """
            case .merge:
                """
                This graph becomes a new device of the other one, and sends everything there that it \
                holds. Both contents are in the other graph then. This can't be undone, and you are asked \
                again before it is done.
                """
            }
        }
    }

    let settings: SyncSettings
    let purpose: Purpose
    @State private var remote: RemoteOptions
    @State private var graphID: String
    @State private var entry = CredentialsEntry()
    @State private var code = ""
    @State private var problem: String?
    @FocusState private var isEntering: Bool
    @Environment(\.dismiss) private var dismiss

    init(settings: SyncSettings, purpose: Purpose, remote: RemoteOptions?, graphID: String = "") {
        self.settings = settings
        self.purpose = purpose
        _remote = State(initialValue: remote ?? .empty)
        _graphID = State(initialValue: graphID)
    }

    private var isKeyMissing: Bool {
        guard purpose == .merge, let target = settings.targetWithoutKey else { return false }
        return target.remote == remote.cleaned && target.graph == (try? GraphID(entered: graphID))
    }

    var body: some View {
        Form {
            if purpose == .merge {
                Section {
                    TextField("Graph id", text: $graphID).code()
                } footer: {
                    Text("The id of the graph to merge into. Its sync settings show it.")
                }
            }
            if isKeyMissing { KeyCodeSection(code: $code, isEntering: $isEntering) }
            BucketFields(remote: $remote, entry: $entry, savedID: settings.accessKeyID) {
                VStack(alignment: .leading, spacing: 8) {
                    Text(purpose.explanation)
                    if purpose == .enable, let text = SyncServiceStart.announcement { Text(text) }
                }
            }
            if let problem {
                Text(settings.adapted(problem)).foregroundStyle(.red)
            }
        }
        .navigationTitle(purpose.title)
        .navigationBarTitleDisplayMode(.inline)
        .toolbar {
            ToolbarItem(placement: .confirmationAction) {
                Button("Continue", action: submit)
                    .disabled(!remote.cleaned.isComplete || purpose == .merge && graphID.isEmpty)
            }
        }
        .onChange(of: settings.action?.phase) { _, phase in
            if phase == .done { dismiss() }
        }
        .onChange(of: isKeyMissing) { code = "" }
        .clearingSecrets { (entry, code) = (CredentialsEntry(), "") }
    }

    private func submit() {
        isEntering = false
        do {
            let remote = remote.cleaned
            try remote.checkEndpoint()
            let graph = purpose == .merge ? try GraphID(entered: graphID) : nil
            problem = nil
            // they stay in the form, so that a mistyped one can be corrected
            if let graph {
                settings.merge(into: graph, at: remote, entry, code: code)
            } else {
                settings.configure(remote, entry)
            }
        } catch {
            problem = describe(error)
        }
    }
}
