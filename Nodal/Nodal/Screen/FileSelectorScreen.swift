//
//  FileSelectorView.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/7/23.
//

import GraphStore
import GraphSync
import SwiftUI
import SyncService

struct FileSelectorScreen: View {
    @State var location: GraphLocation? = nil

    @AppStorage("fileUrlBookmark") var fileUrlBookmark: Data?

    /// The name of the app graph (``AppGraphs``) last opened, if that's what was last opened.
    @AppStorage(FileSelectorScreen.appGraphNameKey) var appGraphName: String?

    static let appGraphNameKey = "appGraphName"

    // start out false so that we don't present the file importer and then immediately
    // hide it in the case that we have saved bookmark data
    @State var presentingFileImporter: Bool = false

    @State private var restored = false

    var body: some View {
        Group {
            if let location {
                RootScreen(location: location, doSelectFile: initiateFileSelection)
            } else {
                GraphPickerView(
                    openFolder: openFolder,
                    openAppGraph: open(appGraph:),
                    openJoined: open(joined:)
                )
                .onAppear(perform: restore)
                .fileImporter(
                    isPresented: $presentingFileImporter,
                    allowedContentTypes: [.folder],
                    onCompletion: setFileURL
                )
            }
        }
        .onChange(of: GraphSessions.shared.removal) { _, removal in
            if let removal, location?.url.standardizedFileURL == removal.directory { initiateFileSelection() }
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
            // mostly the choice on a Mac
            presentingFileImporter = true
            #endif
            return
        }

        var stale = false
        let fileUrl = try? URL(resolvingBookmarkData: fileUrlBookmark, bookmarkDataIsStale: &stale)

        // The bookmark finds a folder that was moved, also to the Trash.
        if let fileUrl, Trash.contains(fileUrl) {
            self.fileUrlBookmark = nil
            return
        }

        guard let fileUrl, Self.canAccess(fileUrl) else {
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

    private func open(joined url: URL) {
        #if targetEnvironment(macCatalyst)
        setFileURL(.success(url))
        #else
        open(appGraph: url)
        #endif
    }

    /// Whether the user has chosen the folder, or the app may read it anyway, as on a Mac.
    private static func canAccess(_ url: URL) -> Bool {
        url.startAccessingSecurityScopedResource() || FileManager.default.isReadableFile(atPath: url.path)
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
            guard Self.canAccess(url) else {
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
/// own SQLite graphs, or a new one, or one that other devices sync.
private struct GraphPickerView: View {
    let openFolder: () -> Void
    let openAppGraph: (URL) -> Void
    let openJoined: (URL) -> Void

    @State private var appGraphs = [URL]()
    @State private var creating = false
    /// The entries of the sync configuration whose directories hold no graph.
    @State private var unfinishedJoins = [GraphConfiguration]()
    @State private var forgettingProblem: String?
    @State private var joining = false
    @State private var bucketToJoin = RemoteOptions.empty

    var body: some View {
        NavigationStack {
            List {
                removals
                if !unfinishedJoins.isEmpty { unfinished }
                #if !targetEnvironment(macCatalyst)
                Section {
                    ForEach(appGraphs, id: \.self) { url in
                        Button(url.lastPathComponent) { openAppGraph(url) }
                    }
                    Button("New graph…", systemImage: "plus") { creating = true }
                    joinButton
                } header: {
                    Text("Graphs on this device")
                } footer: {
                    Text("SQLite graphs that this app keeps.")
                }
                #endif
                Section {
                    Button("Open a graph folder…", systemImage: "folder", action: openFolder)
                    #if targetEnvironment(macCatalyst)
                    joinButton
                    #endif
                } footer: {
                    #if targetEnvironment(macCatalyst)
                    Text("A folder of node files, or a SQLite graph (a folder containing graph.sqlite3).")
                    #else
                    Text("A folder of node files.")
                    #endif
                }
            }
            .navigationTitle("Graphs")
            .sheet(isPresented: $creating) {
                NewGraphSheet(onCreated: openAppGraph)
            }
            .sheet(isPresented: $joining, onDismiss: look) {
                JoinScreen(remote: bucketToJoin, onJoined: openJoined)
            }
        }
        .onAppear(perform: look)
    }

    private func look() {
        appGraphs = AppGraphs.list()
        unfinishedJoins = (try? ConfigurationFile.app.load().withoutAGraph) ?? []
    }

    private func forget(_ entry: GraphConfiguration) {
        Task {
            do {
                try await ServiceContext.app.forget(entry.directory)
                forgettingProblem = nil
            } catch {
                forgettingProblem = SyncAdvice.app.adapted(
                    describe(error), of: URL(filePath: entry.directory, directoryHint: .isDirectory))
            }
            look()
        }
    }

    /// What came of removing graphs from this device.
    @ViewBuilder private var removals: some View {
        let sessions = GraphSessions.shared
        if let removal = sessions.removal {
            Section {
                Text(removal.text).textSelection(.enabled)
                Button("OK", action: sessions.forgetRemoval)
            }
        }
        if !sessions.removalProblems.isEmpty {
            Section("Graphs that aren't deleted yet") {
                ForEach(sessions.removalProblems, id: \.self) { Text($0).textSelection(.enabled) }
            }
        }
    }

    /// A join that was stopped leaves its entry alone.
    private var unfinished: some View {
        Section {
            ForEach(unfinishedJoins, id: \.directory) { entry in
                VStack(alignment: .leading) {
                    Text(URL(filePath: entry.directory).lastPathComponent)
                    Text("Graph \(entry.graphID.hex) in \(entry.remote.remote.description)")
                        .font(.footnote).foregroundStyle(.secondary)
                    if entry.isLeftByARemoval {
                        Text("It was being removed from this device, and its folder is gone."
                            + (ServiceContext.app.trash == nil ? "" : " It may be in the Trash."))
                            .font(.footnote)
                    }
                    HStack(spacing: 24) {
                        if !entry.isLeftByARemoval {
                            Button("Join it again…") {
                                bucketToJoin = entry.remote
                                joining = true
                            }
                        }
                        // Whoever has something there still decides what becomes of it.
                        if !FileManager.default.fileExists(atPath: entry.directory) {
                            Button("Forget") { forget(entry) }
                        }
                    }
                    .buttonStyle(.borderless)
                }
            }
            if let forgettingProblem { Text(forgettingProblem).foregroundStyle(.red) }
        } header: {
            Text("Not on this device yet")
        } footer: {
            Text("""
                The sync settings name these graphs, but there is no graph in their folders. If joining one \
                was interrupted, join it again under the same name. If you deleted one on purpose, or don't \
                want it here, forget it: this removes only its sync settings on this device.
                """)
        }
    }

    private var joinButton: some View {
        Button("Join a synced graph…", systemImage: "arrow.triangle.2.circlepath") {
            bucketToJoin = .empty
            joining = true
        }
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

#if DEBUG
#Preview {
    FileSelectorScreen()
}
#endif
