//
//  JoinScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import GraphStore
import GraphSync
import SwiftUI
import SyncService

/// Joins a synced graph: shows those in the storage that this device knows, or asks for another one, and
/// creates the chosen graph here.
struct JoinScreen: View {
    let onJoined: (URL) -> Void
    /// The storage to begin with, if one is given.
    private let remote: RemoteOptions
    @State private var joining: GraphJoining
    @Environment(\.dismiss) private var dismiss

    init(joining: GraphJoining? = nil, remote: RemoteOptions = .empty, onJoined: @escaping (URL) -> Void) {
        _joining = State(initialValue: joining ?? GraphJoining())
        self.remote = remote
        self.onJoined = onJoined
    }

    var body: some View {
        NavigationStack(path: $joining.path) {
            first
                .navigationTitle("Join a synced graph")
                .toolbar {
                    ToolbarItem(placement: .cancellationAction) {
                        Button("Cancel") {
                            joining.stop()
                            dismiss()
                        }
                    }
                }
                .navigationDestination(for: GraphJoining.Step.self) { step in
                    switch step {
                    case .storage:
                        let known = joining.known ?? []
                        // it can hold graphs that the listing doesn't look for
                        StorageForm(joining: joining, remote: known.count == 1 ? known[0].remote : .empty)
                            .navigationTitle("Another place")
                    case .graphs: FoundGraphs(joining: joining)
                    case .graph(let graph): NewDeviceForm(joining: joining, graph: graph)
                    }
                }
        }
        .interactiveDismissDisabled(joining.isWorking)
        .onChange(of: joining.joined) { _, joined in
            if let joined, joined.note == nil { open(joined) }
        }
        .alert("The graph is joined", isPresented: .constant(joining.joined?.note != nil)) {
            Button("Open the graph") { if let joined = joining.joined { open(joined) } }
        } message: {
            Text(joining.joined?.note ?? "")
        }
    }

    @ViewBuilder private var first: some View {
        if remote.isComplete || joining.known?.isEmpty == true {
            StorageForm(joining: joining, remote: remote)
        } else {
            KnownGraphs(joining: joining)
        }
    }

    private func open(_ joined: GraphJoining.Joined) {
        dismiss()
        onJoined(joined.directory)
    }
}

/// The graphs in the buckets whose credentials this device has.
private struct KnownGraphs: View {
    let joining: GraphJoining

    var body: some View {
        Form {
            ForEach(joining.known ?? [], id: \.remote) { bucket in
                Section {
                    if let graphs = bucket.graphs {
                        GraphLinks(graphs: graphs)
                        if graphs.isEmpty { Text("There are no graphs here.") }
                    } else if bucket.problem == nil {
                        ProgressView()
                    }
                    if let problem = bucket.problem {
                        Text(problem).foregroundStyle(.red).textSelection(.enabled)
                    }
                } header: {
                    Text("Bucket \(bucket.remote.bucket)")
                } footer: {
                    Text(bucket.remote.endpoint)
                }
            }
            Section {
                NavigationLink("Another bucket or prefix…", value: GraphJoining.Step.storage)
            }
        }
        .navigationBarTitleDisplayMode(.inline)
        .task { await joining.lookInKnownBuckets() }
    }
}

/// Asks for a bucket, and for its credentials if there are none.
private struct StorageForm: View {
    let joining: GraphJoining
    @State var remote: RemoteOptions
    @State private var entry = CredentialsEntry()

    var body: some View {
        Form {
            BucketFields(remote: $remote, entry: $entry, savedID: joining.accessKeyID) {
                VStack(alignment: .leading, spacing: 8) {
                    Text("Those of the graph on a device that syncs it already. Its sync settings show them.")
                    if joining.known?.isEmpty == true {
                        Text("""
                            iCloud Keychain brings them from your other devices. If this one is new, that \
                            can take a few minutes: open this again then, and there is nothing to type.
                            """)
                    }
                }
            }
            JoinState(joining: joining, work: "Looking for graphs…")
        }
        .disabled(joining.isWorking)
        .navigationBarTitleDisplayMode(.inline)
        .toolbar {
            ToolbarItem(placement: .confirmationAction) {
                Button("Continue") { joining.look(in: remote.cleaned, entry) }
                    .disabled(!canLook)
            }
        }
        // they are stored by then
        .onChange(of: joining.path) { entry = CredentialsEntry() }
        .clearingSecrets { entry = CredentialsEntry() }
    }

    private var canLook: Bool {
        let remote = remote.cleaned
        return !joining.isWorking && remote.isComplete
            && (!remote.needsCredentials || !entry.isEmpty(for: remote)
                || (try? joining.accessKeyID(for: remote)) != nil)
    }
}

/// What goes on in a step, or why it didn't go on.
private struct JoinState: View {
    let joining: GraphJoining
    let work: String

    var body: some View {
        if joining.isWorking {
            Section {
                HStack(spacing: 12) {
                    ProgressView()
                    Text(work)
                }
            }
        } else if let problem = joining.problem {
            Section { Text(problem).foregroundStyle(.red).textSelection(.enabled) }
        }
    }
}

private struct FoundGraphs: View {
    let joining: GraphJoining
    @State private var id = ""
    @State private var problem: String?

    var body: some View {
        Form {
            Section {
                GraphLinks(graphs: joining.found)
                if joining.found.isEmpty {
                    Text("There are no graphs here. Check the bucket and the prefix.")
                }
            } header: {
                Text("Graphs in the storage")
            } footer: {
                if !joining.found.isEmpty {
                    Text("""
                        Names stay on the devices, so only the ids are here. The sync settings of a graph show \
                        its id.
                        """)
                }
            }
            Section("Another graph id") {
                TextField("Graph id", text: $id).code()
                if let problem { Text(problem).foregroundStyle(.red) }
                Button("Continue") {
                    do {
                        let graph = FoundGraph(try GraphID(entered: id), at: joining.remote)
                        joining.path.append(.graph(graph))
                        problem = nil
                    } catch {
                        problem = describe(error)
                    }
                }
                .disabled(id.isEmpty)
            }
        }
        .navigationTitle("Choose a graph")
        .navigationBarTitleDisplayMode(.inline)
    }
}

/// Graphs to choose from. Only their prefixes are names that a user can know.
private struct GraphLinks: View {
    let graphs: [FoundGraph]

    var body: some View {
        ForEach(graphs, id: \.self) { found in
            NavigationLink(value: GraphJoining.Step.graph(found)) {
                VStack(alignment: .leading, spacing: 2) {
                    if !found.remote.prefix.isEmpty { Text(found.remote.prefix) }
                    GraphIDText(graph: found.graph).foregroundStyle(.secondary)
                }
            }
        }
    }
}

private struct GraphIDText: View {
    let graph: GraphID

    var body: some View {
        Text(graph.hex)
            .font(.footnote.monospaced())
            // no language, so that no line ends with a hyphen
            .typesettingLanguage(Locale.Language(identifier: "zxx"))
    }
}

private struct NewDeviceForm: View {
    let joining: GraphJoining
    let graph: FoundGraph
    @State private var name: String
    @State private var code = ""
    @State private var parent = AppGraphs.newGraphs
    @State private var isChoosing = false
    @FocusState private var isEntering: Bool

    init(joining: GraphJoining, graph: FoundGraph) {
        self.joining = joining
        self.graph = graph
        _name = State(initialValue: AppGraphs.unusedName(for: graph.remote))
    }

    var body: some View {
        Form {
            Section("Graph") { GraphIDText(graph: graph.graph) }
            Section {
                TextField("Name", text: $name).focused($isEntering)
                #if targetEnvironment(macCatalyst)
                LabeledContent("In", value: (parent.path as NSString).abbreviatingWithTildeInPath)
                Button("Choose another folder…") { isChoosing = true }
                #endif
            } header: {
                Text("On this device")
            } footer: {
                VStack(alignment: .leading, spacing: 8) {
                    Text("""
                        The graph gets this name here. It then reads its history from the storage, and can't be \
                        changed until that is done.
                        """)
                    if let text = SyncServiceStart.announcement { Text(text) }
                }
            }
            JoinState(joining: joining, work: "Joining…")
            if joining.isWorking { Button("Stop") { joining.stop() } }
            if joining.isKeyMissing {
                Section {
                    SecretField(title: "Key code", text: $code).focused($isEntering)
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
        .navigationTitle("Join the graph")
        .navigationBarTitleDisplayMode(.inline)
        .navigationBarBackButtonHidden(joining.isWorking)
        .toolbar {
            ToolbarItem(placement: .confirmationAction) {
                Button("Join") {
                    isEntering = false
                    joining.join(graph, as: name, in: parent, code: code)
                }
                .disabled(joining.isWorking || name.allSatisfy(\.isWhitespace))
            }
        }
        .onChange(of: joining.joined) { code = "" }
        .onChange(of: joining.isKeyMissing) { code = "" }
        .clearingSecrets { code = "" }
        #if targetEnvironment(macCatalyst)
        .fileImporter(isPresented: $isChoosing, allowedContentTypes: [.folder]) { result in
            if let url = try? result.get() { parent = url }
        }
        #endif
    }
}
