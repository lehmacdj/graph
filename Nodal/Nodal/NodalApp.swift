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
        if CommandLine.arguments.dropFirst() == [SyncServiceAgent.renewArgument] {
            SyncServiceAgent.renewAndExit()
        }
        Task { await SyncServiceAgent.updateLinkOnLaunch() }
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
        #if !targetEnvironment(macCatalyst)
        .backgroundTask(.appRefresh(EmbeddedSync.refreshIdentifier)) {
            await EmbeddedSync.shared?.refresh()
        }
        #endif
        // of all windows together: in the background only once none is left in the foreground
        .onChange(of: scenePhase) { _, newPhase in
            switch newPhase {
            case .active, .inactive:
                Task { await filePresenterManager.unbackground() }
                #if !targetEnvironment(macCatalyst)
                EmbeddedSync.shared?.start()
                #endif
            case .background:
                Task { await filePresenterManager.background() }
                #if !targetEnvironment(macCatalyst)
                EmbeddedSync.shared?.stop()
                #endif
            @unknown default:
                logWarn("unknown new scene phase")
            }
        }
    }
}
