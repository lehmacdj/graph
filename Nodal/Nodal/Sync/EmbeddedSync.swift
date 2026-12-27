//
//  EmbeddedSync.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/26/26.
//

import BackgroundTasks
import GraphStore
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

extension ServiceContext {
    /// With the places where this app and the sync service keep keys and credentials.
    static var app: ServiceContext {
        var context = ServiceContext(
            configuration: .app, workingDirectory: .applicationSupportDirectory,
            keys: KeychainGraphKeyStore(), credentials: KeychainCredentialStore())
        #if DEBUG && targetEnvironment(simulator)
        // An unsigned build can't use the Keychain. This is only for trying the app.
        if let path = ProcessInfo.processInfo.environment["SYNC_SECRETS_DIRECTORY"] {
            let directory = URL(filePath: path, directoryHint: .isDirectory)
            context.keys = FileGraphKeyStore(url: directory.appending(path: "keys.json"))
            context.credentials = FileCredentialStore(url: directory.appending(path: "credentials.json"))
        }
        #endif
        return context
    }
}

#if !targetEnvironment(macCatalyst)
/// What other devices call this one, in every graph.
enum DeviceName {
    private static let key = "syncDeviceName"

    /// What iOS says: the model, unless Apple allows the app to know more.
    @MainActor static var system: String { UIDevice.current.name }

    /// What the user has chosen instead.
    static var chosen: String? {
        get { UserDefaults.standard.string(forKey: key) }
        set {
            let name = newValue?.trimmingCharacters(in: .whitespacesAndNewlines) ?? ""
            let chosen = name.isEmpty ? nil : name
            if chosen == self.chosen { return }
            UserDefaults.standard.set(chosen, forKey: key)
            // the engine writes it with the next status of the device
            DarwinNotification.post(ConfigurationFile.changedNotification)
        }
    }
}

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
        let context = ServiceContext.app
        service = EmbeddedService(
            configuration: context.configuration, keys: context.keys, credentials: context.credentials,
            options: .app, deviceName: { [name = DeviceName.system] in DeviceName.chosen ?? name },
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
