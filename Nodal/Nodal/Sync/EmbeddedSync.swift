//
//  EmbeddedSync.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/26/26.
//

import BackgroundTasks
import SyncService
import UIKit

extension ConfigurationFile {
    /// How this app syncs graphs. On a Mac it is the sync service's file. On iOS it is the app's own,
    /// and names the graphs relative to Application Support, whose path can change with an update.
    static var app: ConfigurationFile {
        #if targetEnvironment(macCatalyst)
        ConfigurationFile()
        #else
        ConfigurationFile(base: .applicationSupportDirectory)
        #endif
    }
}

#if !targetEnvironment(macCatalyst)
/// Syncs the app's graphs on iOS, while any scene is in the foreground
/// (docs/storage-sync-next/processes-on-one-device.md, The iOS app). A Mac has the sync service for it.
@MainActor
final class EmbeddedSync {
    /// Nil as the host of unit tests.
    static let shared = ProcessInfo.processInfo.environment["XCTestConfigurationFilePath"] == nil
        ? EmbeddedSync() : nil

    /// Info.plist permits it.
    static let refreshIdentifier = "io.github.lehmacdj.view.refresh"

    private let service: EmbeddedService

    private init() {
        let device = UIDevice.current
        let version = Bundle.main.infoDictionary?["CFBundleShortVersionString"] as? String
        service = EmbeddedService(
            configuration: .app, keys: KeychainGraphKeyStore(), credentials: KeychainCredentialStore(),
            options: .app, deviceName: { [name = device.name] in name },
            program: "Nodal\(version.map { " \($0)" } ?? ""), \(device.systemName) \(device.systemVersion)")
        service.finishInterrupted(in: AppGraphs.list())
    }

    func start() { service.start() }

    /// Sends what is left while iOS still lets the app run. What isn't sent by then waits for the next
    /// start.
    func stop() {
        scheduleRefresh()
        let application = UIApplication.shared
        var time = UIBackgroundTaskIdentifier.invalid
        func end() {
            if time != .invalid { application.endBackgroundTask(time) }
            time = .invalid
        }
        time = application.beginBackgroundTask(withName: "Send changes") { [service] in
            service.hurry()
            end()
        }
        let stopped = service.stop()
        if time == .invalid { service.hurry() }
        Task {
            await stopped.value
            end()
        }
    }

    /// Sends what still waits and looks for what others have sent. iOS decides when.
    func refresh() async {
        scheduleRefresh()
        let refresh = service.refresh()
        await withTaskCancellationHandler {
            await refresh.value
        } onCancel: {
            Task { @MainActor [service] in service.hurry() }
        }
    }

    private func scheduleRefresh() {
        guard let graphs = try? ConfigurationFile.app.load().graphs,
            graphs.contains(where: { !$0.graph.isStopped })
        else { return }
        do {
            try BGTaskScheduler.shared.submit(BGAppRefreshTaskRequest(identifier: Self.refreshIdentifier))
        } catch {
            // the simulator has none
            logWarn("can't ask for a sync in the background: \(describe(error))")
        }
    }
}
#endif
