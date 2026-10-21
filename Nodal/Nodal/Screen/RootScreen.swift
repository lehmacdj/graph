//
//  RootScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/10/21.
//

import GraphStore
import SwiftUI

struct RootScreen: View {
    let location: GraphLocation
    let doSelectFile: () -> ()

    @Environment(\.filePresenterManager) var filePresenterManager
    @State private var graphRepository: Loading<GraphRepository> = .loading
    /// The open SQLite graph, if that's what is shown.
    @State private var session: GraphSession?
    @State private var showingSyncSettings = false
    @State private var path: [NavToNode] = []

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
                if session != nil {
                    ToolbarItem(placement: .navigationBarLeading) {
                        Button {
                            showingSyncSettings = true
                        } label: {
                            Image(systemName: "arrow.triangle.2.circlepath.icloud")
                        }
                    }
                }
            }
            .navigationDestination(for: NavToNode.self) { nav in
                NodeScreen(of: nav.vm)
            }
        }
        .sheet(isPresented: $showingSyncSettings) {
            if let session {
                SyncSettingsScreen(session: session)
            }
        }
        .task(id: location) {
            graphRepository = .loading
            session = nil
            do {
                graphRepository = .loaded(try await openRepository())
            } catch is CancellationError {
                graphRepository = .loading
            } catch {
                logError(error)
                graphRepository = .failed(error)
            }
        }
        .navigationViewStyle(StackNavigationViewStyle())
    }

    struct SQLiteGraphOutsideApp: Error, CustomStringConvertible {
        var description: String {
            "This folder holds a SQLite graph. On iPhone and iPad the app keeps SQLite graphs itself: "
                + "create one, or join a synced graph, from the list of graphs."
        }
    }

    private func openRepository() async throws -> GraphRepository {
        switch location {
        case .folder(let url):
            guard GraphStore.isGraph(url) else {
                return try await FilesystemGraphRepository(basePath: url, filePresenterManager: filePresenterManager)
            }
            #if targetEnvironment(macCatalyst)
            // on a Mac the app is only a client: graph-syncd syncs the graph
            let session = try await GraphSessions.shared.session(for: url, runsEngine: false)
            self.session = session
            return session.repository
            #else
            throw SQLiteGraphOutsideApp()
            #endif
        case .appGraph(let url):
            let session = try await GraphSessions.shared.session(for: url, runsEngine: true)
            self.session = session
            return session.repository
        }
    }
}
