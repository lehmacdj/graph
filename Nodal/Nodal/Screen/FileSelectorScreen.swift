//
//  FileSelectorView.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/7/23.
//

import SwiftUI
import SyncService

struct FileSelectorScreen: View {
    @State var location: GraphLocation? = nil

    @AppStorage("fileUrlBookmark") var fileUrlBookmark: Data?

    /// The name of the app graph (``AppGraphs``) last opened, if that's what was last opened.
    @AppStorage(FileSelectorScreen.appGraphNameKey) var appGraphName: String?

    static let appGraphNameKey = "appGraphName"

    /// The app graph last opened, for background refresh.
    static var lastAppGraph: URL? {
        UserDefaults.standard.string(forKey: appGraphNameKey).map { AppGraphs.url(named: $0) }
    }

    // start out false so that we don't present the file importer and then immediately
    // hide it in the case that we have saved bookmark data
    @State var presentingFileImporter: Bool = false

    @State private var restored = false

    var body: some View {
        if let location {
            RootScreen(location: location, doSelectFile: initiateFileSelection)
        } else {
            GraphPickerView(
                openFolder: openFolder,
                openAppGraph: open(appGraph:)
            )
            .onAppear(perform: restore)
            .fileImporter(
                isPresented: $presentingFileImporter,
                allowedContentTypes: [.folder],
                onCompletion: setFileURL
            )
        }
    }

    /// Reopens what was open last time.
    private func restore() {
        guard !restored else { return }
        restored = true

        if let appGraphName {
            let url = AppGraphs.url(named: appGraphName)
            if FileManager.default.fileExists(atPath: url.path) {
                location = .appGraph(url)
                return
            }
            self.appGraphName = nil
        }

        // set the location from a bookmark if we have one
        guard let fileUrlBookmark else {
            #if targetEnvironment(macCatalyst)
            // folders are the only choice on a Mac
            presentingFileImporter = true
            #endif
            return
        }

        var stale = false
        let fileUrl = try? URL(resolvingBookmarkData: fileUrlBookmark, bookmarkDataIsStale: &stale)

        guard let fileUrl, fileUrl.startAccessingSecurityScopedResource() else {
            logWarn("unable to start accessing fileUrl resolved from bookmark data")
            return
        }

        if stale {
            self.fileUrlBookmark = try? fileUrl.bookmarkData()
        }
        location = .folder(fileUrl)
    }

    private func openFolder() {
        // TODO(iOS 16): check if this is still necessary
        // workaround error causing dismissing the the fileImporter sheet
        // with a swipe causing presentingFileImporter to be stuck in on state
        // https://stackoverflow.com/questions/69613669
        if presentingFileImporter {
            presentingFileImporter = false
            DispatchQueue.main.asyncAfter(deadline: .now() + 0.05) {
                presentingFileImporter = true
            }
        } else {
            presentingFileImporter = true
        }
    }

    private func open(appGraph url: URL) {
        stopAccessingFolder()
        fileUrlBookmark = nil
        appGraphName = url.lastPathComponent
        location = .appGraph(url)
    }

    private func stopAccessingFolder() {
        if case .folder(let oldUrl) = location {
            oldUrl.stopAccessingSecurityScopedResource()
        }
    }

    func initiateFileSelection() {
        stopAccessingFolder()
        location = nil
        fileUrlBookmark = nil
        appGraphName = nil
    }

    func setFileURL(_ result: Result<URL, Error>) {
        switch result {
        case .success(let url):
            guard url.startAccessingSecurityScopedResource() else {
                logWarn("wasn't granted access to \(url)")
                return
            }

            logInfo("successfully got access to \(url)")
            stopAccessingFolder()
            fileUrlBookmark = try? url.bookmarkData()
            appGraphName = nil
            location = .folder(url)
        case .failure(let error):
            logError(error)
            location = nil
        }
    }
}

/// Chooses a graph: a folder (node files, or on a Mac a SQLite graph), or on iOS one of the app's
/// own SQLite graphs, a new one, or a new device of a synced graph.
private struct GraphPickerView: View {
    let openFolder: () -> Void
    let openAppGraph: (URL) -> Void

    @State private var appGraphs = [URL]()
    @State private var creating = false
    @State private var joining = false

    var body: some View {
        NavigationStack {
            List {
                #if !targetEnvironment(macCatalyst)
                Section {
                    ForEach(appGraphs, id: \.self) { url in
                        Button(url.lastPathComponent) { openAppGraph(url) }
                    }
                    Button("New graph…", systemImage: "plus") { creating = true }
                    Button("Join a synced graph…", systemImage: "icloud.and.arrow.down") { joining = true }
                } header: {
                    Text("Graphs on this device")
                } footer: {
                    Text("SQLite graphs that this app keeps and syncs.")
                }
                #endif
                Section {
                    Button("Open a graph folder…", systemImage: "folder", action: openFolder)
                } footer: {
                    #if targetEnvironment(macCatalyst)
                    Text("A folder of node files, or a SQLite graph (a folder containing graph.sqlite3), which graph-syncd syncs.")
                    #else
                    Text("A folder of node files.")
                    #endif
                }
            }
            .navigationTitle("Graphs")
            .sheet(isPresented: $creating) {
                NewGraphSheet(onCreated: openAppGraph)
            }
            .sheet(isPresented: $joining) {
                JoinGraphSheet(onJoined: openAppGraph)
            }
        }
        .onAppear { appGraphs = AppGraphs.list() }
    }
}

private struct NewGraphSheet: View {
    let onCreated: (URL) -> Void

    @Environment(\.dismiss) private var dismiss
    @State private var name = ""
    @State private var problem: String?

    var body: some View {
        NavigationStack {
            Form {
                TextField("Name", text: $name)
                if let problem {
                    Text(problem).foregroundStyle(.red)
                }
            }
            .navigationTitle("New graph")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .cancellationAction) {
                    Button("Cancel") { dismiss() }
                }
                ToolbarItem(placement: .confirmationAction) {
                    Button("Create") {
                        Task {
                            do {
                                let url = try await AppGraphs.create(named: name)
                                dismiss()
                                onCreated(url)
                            } catch {
                                problem = describe(error)
                            }
                        }
                    }
                }
            }
        }
    }
}

private struct JoinGraphSheet: View {
    let onJoined: (URL) -> Void

    @Environment(\.dismiss) private var dismiss
    @State private var name = ""
    @State private var graphID = ""
    @State private var settings = SyncSettings()
    @State private var accessKeyID = ""
    @State private var secretAccessKey = ""
    /// Read once, not at every keystroke.
    @State private var savedAccessKeyID: String?
    @State private var problem: String?

    var body: some View {
        NavigationStack {
            Form {
                Section {
                    TextField("Name", text: $name)
                    TextField("Graph id", text: $graphID, prompt: Text("32 hexadecimal digits"))
                        .font(.body.monospaced())
                        .textInputAutocapitalization(.never)
                        .autocorrectionDisabled()
                } footer: {
                    Text("This device downloads the graph and syncs it from now on.")
                }
                ObjectStorageFields(
                    settings: $settings,
                    accessKeyID: $accessKeyID,
                    secretAccessKey: $secretAccessKey,
                    savedAccessKeyID: savedAccessKeyID
                )
                if let problem {
                    Text(problem).foregroundStyle(.red)
                }
            }
            .task {
                savedAccessKeyID = try? KeychainCredentialStore.app.load()?.accessKeyID
            }
            .navigationTitle("Join a graph")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .cancellationAction) {
                    Button("Cancel") { dismiss() }
                }
                ToolbarItem(placement: .confirmationAction) {
                    Button("Join") {
                        Task {
                            do {
                                let url = try await AppGraphs.join(
                                    named: name,
                                    graphID: graphID,
                                    settings: settings,
                                    accessKeyID: accessKeyID,
                                    secretAccessKey: secretAccessKey
                                )
                                dismiss()
                                onJoined(url)
                            } catch {
                                problem = describe(error)
                            }
                        }
                    }
                    .disabled(!settings.isComplete)
                }
            }
        }
    }
}

#if DEBUG
#Preview {
    FileSelectorScreen()
}
#endif
