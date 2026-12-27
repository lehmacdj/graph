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
            }
            .navigationDestination(for: NavToNode.self) { nav in
                NodeScreen(of: nav.vm)
            }
        }
        .safeAreaInset(edge: .bottom, spacing: 0) {
            if case .loaded(let repository) = graphRepository, let graph = repository as? LogGraphRepository {
                SyncStatusBar(store: graph.store).id(ObjectIdentifier(graph))
            }
        }
        .task(id: location) {
            graphRepository = .loading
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
