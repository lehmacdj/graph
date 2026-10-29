//
//  NodalApp.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/10/21.
//

import BackgroundTasks
import SwiftUI

@main
struct NodalApp: App {
    init() {
        #if targetEnvironment(macCatalyst)
        SyncServiceAgent.registerOnLaunch()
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
        }
        .onChange(of: scenePhase) { _, newPhase in
            switch newPhase {
            case .active:
                Task { await filePresenterManager.unbackground() }
                Task { await GraphSessions.shared.didBecomeActive() }
            case .inactive:
                Task { await filePresenterManager.unbackground() }
            case .background:
                Task { await filePresenterManager.background() }
                SyncLifecycle.didEnterBackground()
            @unknown default:
                logWarn("unknown new scene phase")
            }
        }
        #if !targetEnvironment(macCatalyst)
        .backgroundTask(.appRefresh(SyncLifecycle.appRefreshIdentifier)) {
            await SyncLifecycle.appRefresh()
        }
        #endif
    }
}

/// The embedded sync engine's life around the app's (docs/storage-sync.md, Uploading after the iOS
/// app leaves the foreground). On a Mac the app never runs an engine, so there is nothing to do.
@MainActor
enum SyncLifecycle {
    static let appRefreshIdentifier = "io.github.lehmacdj.view.sync"

    /// Uploads what is pending inside a background task extension of runtime, and schedules a
    /// refresh that uploads anything still pending and looks for remote changes later.
    static func didEnterBackground() {
        #if !targetEnvironment(macCatalyst)
        let application = UIApplication.shared
        let backgroundTask = BackgroundTaskBox()
        backgroundTask.identifier = application.beginBackgroundTask(withName: "Upload graph changes") {
            // the time ran out: stop the work, then end the task as iOS requires, before returning
            backgroundTask.work?.cancel()
            backgroundTask.end()
        }
        backgroundTask.work = Task {
            await GraphSessions.shared.didEnterBackground()
            backgroundTask.end()
        }
        scheduleAppRefresh()
        #endif
    }

    /// Background refresh. When the time runs out, the system cancels the task: then it returns at
    /// once (``untilCancelled(_:)``).
    static func appRefresh() async {
        scheduleAppRefresh()
        await untilCancelled {
            await GraphSessions.shared.backgroundRefresh(lastAppGraph: FileSelectorScreen.lastAppGraph)
        }
    }

    private static func scheduleAppRefresh() {
        #if !targetEnvironment(macCatalyst)
        let request = BGAppRefreshTaskRequest(identifier: appRefreshIdentifier)
        request.earliestBeginDate = Date(timeIntervalSinceNow: 15 * 60)
        do {
            try BGTaskScheduler.shared.submit(request)
        } catch {
            // e.g. in the simulator, or with background app refresh turned off
            logWarn("can't schedule background sync: \(error)")
        }
        #endif
    }
}

#if !targetEnvironment(macCatalyst)
/// The identifier of a `beginBackgroundTask` extension, ended once.
@MainActor
private final class BackgroundTaskBox {
    var identifier = UIBackgroundTaskIdentifier.invalid
    /// The work done in the extension of runtime.
    var work: Task<Void, Never>?

    func end() {
        guard identifier != .invalid else { return }
        UIApplication.shared.endBackgroundTask(identifier)
        identifier = .invalid
    }
}
#endif
