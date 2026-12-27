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

    var isEmpty: Bool { accessKeyID.isEmpty && secret.isEmpty }
}

/// The fields for the credentials of a bucket: the one place that asks for them. Storage of Azure takes
/// only a SAS, which has its id in it.
struct CredentialsFields: View {
    let remote: RemoteOptions
    /// The access key id whose secret is stored.
    let savedID: String?
    @Binding var entry: CredentialsEntry

    static func state(_ remote: RemoteOptions, savedID: String?) -> String {
        if let savedID { return "Saved on this device for \(savedID); leave empty to keep them" }
        return remote.asksForAccessKeyID
            ? "Not set: enter the access key id and secret of your bucket"
            : "Not set: enter the shared access signature (SAS) of your container"
    }

    var body: some View {
        Text(Self.state(remote, savedID: savedID))
            .font(.callout)
            .foregroundStyle(.secondary)
        if remote.asksForAccessKeyID {
            TextField("Access key id", text: $entry.accessKeyID).code()
        }
        SecureField(
            remote.asksForAccessKeyID ? "Secret access key" : "Shared access signature (SAS)",
            text: $entry.secret)
            .code()
    }
}

extension View {
    /// For a text that isn't one of a language.
    fileprivate func code() -> some View {
        autocorrectionDisabled().textInputAutocapitalization(.never)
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
    @State private var graphID = ""
    @State private var entry = CredentialsEntry()
    @State private var problem: String?
    @Environment(\.dismiss) private var dismiss

    init(settings: SyncSettings, purpose: Purpose, remote: RemoteOptions?) {
        self.settings = settings
        self.purpose = purpose
        _remote = State(
            initialValue: remote ?? RemoteOptions(endpoint: "", bucket: "", prefix: ""))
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
            Section {
                field("Endpoint", "https://…", $remote.endpoint).keyboardType(.URL)
                field("Bucket", "Name", $remote.bucket)
                field("Region", "auto", $remote.region)
                field("Prefix", "None", $remote.prefix)
            } header: {
                Text("Object storage")
            } footer: {
                VStack(alignment: .leading, spacing: 8) {
                    Text(purpose.explanation)
                    if purpose == .enable, let text = SyncServiceStart.announcement { Text(text) }
                }
            }
            if entered.needsCredentials, !entered.endpoint.isEmpty, !entered.bucket.isEmpty {
                Section("Credentials") {
                    CredentialsFields(
                        remote: entered, savedID: settings.accessKeyID(for: entered), entry: $entry)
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
                    .disabled(entered.endpoint.isEmpty || entered.bucket.isEmpty
                        || purpose == .merge && graphID.isEmpty)
            }
        }
        .onChange(of: settings.action?.phase) { _, phase in
            if phase == .done { dismiss() }
        }
    }

    private func field(_ name: String, _ prompt: String, _ text: Binding<String>) -> some View {
        VStack(alignment: .leading, spacing: 2) {
            Text(name).font(.caption).foregroundStyle(.secondary)
            TextField(prompt, text: text).code().accessibilityLabel(name)
        }
    }

    private var entered: RemoteOptions { Self.cleaned(remote) }

    /// Without the spaces and slashes that come with a copied text.
    static func cleaned(_ remote: RemoteOptions) -> RemoteOptions {
        func trimmed(_ text: String) -> String { text.trimmingCharacters(in: .whitespacesAndNewlines) }
        let region = trimmed(remote.region)
        return RemoteOptions(
            endpoint: trimmed(remote.endpoint), bucket: trimmed(remote.bucket),
            prefix: trimmed(remote.prefix).trimmingCharacters(in: CharacterSet(charactersIn: "/")),
            region: region.isEmpty ? "auto" : region)
    }

    private func submit() {
        do {
            let remote = entered
            try remote.checkEndpoint()
            let graph = GraphID(hex: graphID.trimmingCharacters(in: .whitespacesAndNewlines).lowercased())
            if purpose == .merge, graph == nil { throw NoGraphID() }
            if !entry.isEmpty {
                try settings.saveCredentials(
                    for: remote, accessKeyID: entry.accessKeyID, secret: entry.secret)
                entry = CredentialsEntry()
            }
            problem = nil
            if purpose == .merge, let graph {
                settings.merge(into: graph, at: remote)
            } else {
                settings.configure(remote)
            }
        } catch {
            problem = describe(error)
        }
    }

    struct NoGraphID: LocalizedError, CustomStringConvertible {
        var description: String {
            "That isn't the id of a graph, which has 32 digits from 0 to 9 and a to f (invalid-graph-id)"
        }
        var errorDescription: String? { description }
    }
}
