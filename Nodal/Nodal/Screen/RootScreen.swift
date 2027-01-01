//
//  RootScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/10/21.
//

import GraphLogStore
import GraphSync
import SwiftUI
import SyncService

/// Says whenever the window that it is in comes to the front. On a Mac, the scene stays active behind
/// other apps and windows, so `scenePhase` doesn't say that.
struct WindowObserver: UIViewRepresentable {
    let cameToFront: () -> Void

    func makeUIView(context: Context) -> Marker { Marker() }
    func updateUIView(_ marker: Marker, context: Context) { marker.cameToFront = cameToFront }

    final class Marker: UIView {
        var cameToFront: () -> Void = {}

        override func didMoveToWindow() {
            super.didMoveToWindow()
            let (center, name) = (NotificationCenter.default, UIWindow.didBecomeKeyNotification)
            center.removeObserver(self, name: name, object: nil)
            if let window { center.addObserver(self, selector: #selector(noticeWindow), name: name, object: window) }
        }

        @objc private func noticeWindow() { cameToFront() }
    }
}

struct RootScreen: View {
    let location: GraphLocation
    let doSelectFile: () -> ()

    @Environment(\.filePresenterManager) var filePresenterManager
    @Environment(\.scenePhase) private var scenePhase
    @State private var graphRepository: Loading<GraphRepository> = .loading
    @State private var path: [NavToNode] = []
    /// Nil for a graph of node files, which can't sync.
    @State private var syncSettings: SyncSettings?
    @State private var showsSyncSettings = false

    var body: some View {
        NavigationStack(path: $path) {
            HStack {
                switch graphRepository {
                case .idle:
                    Text("Idle")
                case .loading:
                    Text("Loading...")
                case .loaded(let graphRepository):
                    let nodeVM = GraphRepositoryNodeVM(nid: NID.origin, graphRepository: graphRepository)
                    NodeScreen(of: nodeVM.eraseToAnyNodeVM())
                case .failed(let error):
                    VStack(spacing: 24) {
                        ErrorIndicator(for: error)
                        if let syncSettings {
                            Button("Rebuild this graph") {
                                showsSyncSettings = true
                                syncSettings.rebuild()
                            }
                        }
                    }
                }
            }
            .toolbar {
                ToolbarItem(placement: .navigationBarLeading) {
                    Button(action: doSelectFile) {
                        Image(systemName: "folder")
                    }
                }
                syncItem
            }
            .navigationDestination(for: NavToNode.self) { nav in
                NodeScreen(of: nav.vm).toolbar { syncItem }
            }
        }
        .onChange(of: scenePhase) {
            syncSettings?.status.isInBackground = scenePhase == .background
            if scenePhase == .active { syncSettings?.lookOnReturn() }
        }
        .background(WindowObserver { syncSettings?.lookOnReturn() })
        .sheet(isPresented: $showsSyncSettings) {
            if let syncSettings { SyncScreen(settings: syncSettings) }
        }
        .task(id: Opening(location: location, number: GraphSessions.shared.opening(of: location.url))) {
            graphRepository = .loading
            path = []
            do {
                let repository = try await openRepository()
                graphRepository = .loaded(repository)
                show(syncSettingsOf: (repository as? LogGraphRepository)?.store)
            } catch is CancellationError {
                graphRepository = .loading
            } catch {
                logError(error)
                let (store, failure) = Self.recovery(of: location.url, from: error)
                show(syncSettingsOf: store, openingProblem: describe(failure))
                graphRepository = .failed(failure)
            }
        }
        .onChange(of: syncSettings?.action?.phase) { _, phase in
            if phase == .done, case .failed = graphRepository { GraphSessions.shared.reopen(location.url) }
        }
        .navigationViewStyle(StackNavigationViewStyle())
        .preventSleepingWhileReceiving(syncSettings?.status.state?.isWaitingForAllFiles == true)
        .environment(syncSettings?.status)
    }

    @ToolbarContentBuilder private var syncItem: some ToolbarContent {
        if let syncSettings {
            SyncToolbarItem(settings: syncSettings) { showsSyncSettings = true }
        }
    }

    /// What is to be opened, and for the how manieth time.
    private struct Opening: Hashable {
        let location: GraphLocation
        let number: Int
    }

    /// The settings of a graph that was opened again stay, since they can be on the screen.
    private func show(syncSettingsOf store: LogStore?, openingProblem: String? = nil) {
        guard let store else {
            syncSettings = nil
            return
        }
        if let syncSettings, syncSettings.store.directory == store.directory {
            syncSettings.use(store)
        } else {
            syncSettings = SyncSettings(store: store)
            syncSettings?.lookOnReturn()
        }
        syncSettings?.openingProblem = openingProblem
    }

    /// What the user reads, in words for the app.
    private struct OpeningFailure: LocalizedError, CustomStringConvertible {
        let description: String
        var errorDescription: String? { description }
    }

    /// Damage can keep a graph from opening whose database can still be opened. Its settings have what
    /// repairs it. If that can't be opened either, the error says what is left.
    static func recovery(
        of url: URL, from error: any Error, configuration: ConfigurationFile = .app
    ) -> (store: LogStore?, error: any Error) {
        guard !(error is SQLiteGraphOutsideApp), LogStore.isGraph(url) else { return (nil, error) }
        var (store, error) = (LogStore?.none, error)
        do {
            store = try LogStore(at: url, options: .app)
        } catch let failure {
            let isSynced = (try? configuration.load())?.graph(directory: url.path) != nil
            error = LogStoreError.refusedRebuild(
                of: url.path, isSynced: isSynced, isClosed: true, because: failure)
        }
        return (store, OpeningFailure(description: SyncAdvice.app.adapted(describe(error), of: url)))
    }

    struct SQLiteGraphOutsideApp: Error, CustomStringConvertible {
        var description: String {
            "This folder holds a SQLite graph. On iPhone and iPad the app keeps SQLite graphs itself: "
                + "create one from the list of graphs."
        }
    }

    private func openRepository() async throws -> GraphRepository {
        switch location {
        case .folder(let url):
            guard LogStore.isGraph(url) else {
                return try await FilesystemGraphRepository(basePath: url, filePresenterManager: filePresenterManager)
            }
            #if targetEnvironment(macCatalyst)
            return try await GraphSessions.shared.repository(for: url)
            #else
            throw SQLiteGraphOutsideApp()
            #endif
        case .appGraph(let url):
            return try await GraphSessions.shared.repository(for: url)
        }
    }
}
