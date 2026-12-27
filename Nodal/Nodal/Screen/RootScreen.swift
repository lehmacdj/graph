//
//  RootScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/10/21.
//

import GraphLogStore
import SwiftUI

struct RootScreen: View {
    let location: GraphLocation
    let doSelectFile: () -> ()

    @Environment(\.filePresenterManager) var filePresenterManager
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
                    ErrorIndicator(for: error)
                }
            }
            .toolbar {
                ToolbarItem(placement: .navigationBarLeading) {
                    Button(action: doSelectFile) {
                        Image(systemName: "folder")
                    }
                }
                if syncSettings != nil {
                    ToolbarItem(placement: .navigationBarLeading) {
                        Button("Sync settings", systemImage: "arrow.triangle.2.circlepath") {
                            showsSyncSettings = true
                        }
                    }
                }
            }
            .navigationDestination(for: NavToNode.self) { nav in
                NodeScreen(of: nav.vm)
            }
        }
        .safeAreaInset(edge: .bottom, spacing: 0) {
            if let syncSettings {
                SyncStatusBar(settings: syncSettings) { showsSyncSettings = true }
            }
        }
        .sheet(isPresented: $showsSyncSettings) {
            if let syncSettings { SyncScreen(settings: syncSettings) }
        }
        .task(id: Opening(location: location, number: GraphSessions.shared.opening(of: location.url))) {
            graphRepository = .loading
            path = []
            do {
                let repository = try await openRepository()
                graphRepository = .loaded(repository)
                show(syncSettingsOf: repository)
            } catch is CancellationError {
                graphRepository = .loading
            } catch {
                logError(error)
                graphRepository = .failed(error)
            }
        }
        .navigationViewStyle(StackNavigationViewStyle())
    }

    /// What is to be opened, and for the how manieth time.
    private struct Opening: Hashable {
        let location: GraphLocation
        let number: Int
    }

    /// The settings of a graph that was opened again stay, since they can be on the screen.
    private func show(syncSettingsOf repository: GraphRepository) {
        guard let store = (repository as? LogGraphRepository)?.store else {
            syncSettings = nil
            return
        }
        if let syncSettings, syncSettings.store.directory == store.directory {
            syncSettings.use(store)
        } else {
            syncSettings = SyncSettings(store: store)
        }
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
