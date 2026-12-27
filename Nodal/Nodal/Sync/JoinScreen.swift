//
//  JoinScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import GraphStore
import GraphSync
import SwiftUI

/// Joins a synced graph: asks for its storage, shows the graphs there, and creates the chosen one here.
struct JoinScreen: View {
    let onJoined: (URL) -> Void
    @State private var joining: GraphJoining
    @State private var remote: RemoteOptions
    @State private var entry = CredentialsEntry()
    @Environment(\.dismiss) private var dismiss

    init(joining: GraphJoining? = nil, remote: RemoteOptions = .empty, onJoined: @escaping (URL) -> Void) {
        _joining = State(initialValue: joining ?? GraphJoining())
        _remote = State(initialValue: remote)
        self.onJoined = onJoined
    }

    var body: some View {
        NavigationStack(path: $joining.path) {
            Form {
                BucketFields(remote: $remote, entry: $entry, savedID: joining.accessKeyID) {
                    Text("Those of the graph on a device that syncs it already. Its sync settings show them.")
                }
                JoinState(joining: joining, work: "Looking for graphs…")
            }
            .disabled(joining.isWorking)
            .navigationTitle("Join a synced graph")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .cancellationAction) {
                    Button("Cancel") {
                        joining.stop()
                        dismiss()
                    }
                }
                ToolbarItem(placement: .confirmationAction) {
                    Button("Continue") { joining.look(in: remote.cleaned, entry) }
                        .disabled(!canLook)
                }
            }
            .navigationDestination(for: GraphJoining.Step.self) { step in
                switch step {
                case .graphs: FoundGraphs(joining: joining)
                case .graph(let graph): NewDeviceForm(joining: joining, graph: graph)
                }
            }
        }
        .interactiveDismissDisabled(joining.isWorking)
        // they are stored by then
        .onChange(of: joining.path) { entry = CredentialsEntry() }
        .onChange(of: joining.joined) { _, joined in
            if let joined, joined.note == nil { open(joined) }
        }
        .alert("The graph is joined", isPresented: .constant(joining.joined?.note != nil)) {
            Button("Open the graph") { if let joined = joining.joined { open(joined) } }
        } message: {
            Text(joining.joined?.note ?? "")
        }
    }

    private var canLook: Bool {
        let remote = remote.cleaned
        return !joining.isWorking && remote.isComplete
            && (!remote.needsCredentials || !entry.isEmpty(for: remote)
                || (try? joining.accessKeyID(for: remote)) != nil)
    }

    private func open(_ joined: GraphJoining.Joined) {
        dismiss()
        onJoined(joined.directory)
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
                ForEach(joining.found, id: \.self) { graph in
                    NavigationLink(value: GraphJoining.Step.graph(graph)) { GraphIDText(graph: graph) }
                }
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
                        joining.path.append(.graph(try GraphID(entered: id)))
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
    let graph: GraphID
    @State private var name = ""
    @State private var code = ""
    @State private var parent = AppGraphs.newGraphs
    @State private var isChoosing = false
    @FocusState private var isEntering: Bool

    var body: some View {
        Form {
            Section("Graph") { GraphIDText(graph: graph) }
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
                    TextField("Key code", text: $code, axis: .vertical)
                        .focused($isEntering)
                        .code()
                        .monospaced()
                        .privacySensitive()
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
        .onDisappear { code = "" }
        #if targetEnvironment(macCatalyst)
        .fileImporter(isPresented: $isChoosing, allowedContentTypes: [.folder]) { result in
            if let url = try? result.get() { parent = url }
        }
        #endif
    }
}
