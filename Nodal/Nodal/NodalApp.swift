//
//  NodalApp.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/10/21.
//

import SwiftUI

@main
struct NodalApp: App {
    init() {
        #if targetEnvironment(macCatalyst)
        Task { await SyncServiceAgent.unregisterOnLaunch() }
        #endif
    }

    var body: some Scene {
        FilePresenterBackgroundingScene()
            .environment(\.dateProvider, LiveDateProvider())
    }
}

struct FilePresenterBackgroundingScene: Scene {
    @Environment(\.scenePhase) var scenePhase
    @Environment(\.filePresenterManager) var filePresenterManager

    var body: some Scene {
        WindowGroup {
            FileSelectorScreen()
                .safeAreaInset(edge: .bottom) { WriteNoticesView(notices: .shared) }
        }
        .onChange(of: scenePhase) { _, newPhase in
            switch newPhase {
            case .active:
                Task { await filePresenterManager.unbackground() }
            case .inactive:
                Task { await filePresenterManager.unbackground() }
            case .background:
                Task { await filePresenterManager.background() }
            @unknown default:
                logWarn("unknown new scene phase")
            }
        }
    }
}
