//
//  EmbeddedSync.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/26/26.
//

import BackgroundTasks
import GraphStore
import GraphSync
import SwiftUI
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
        context.conditions = DeviceConditions.changes
        #if targetEnvironment(macCatalyst)
        context.trash = .system
        #endif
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

/// Whether iOS lets the app sync in the background, which the user decides.
@MainActor
@Observable
final class BackgroundRefresh {
    static let shared = BackgroundRefresh()

    private(set) var status = UIApplication.shared.backgroundRefreshStatus
    private(set) var savesPower = ProcessInfo.processInfo.isLowPowerModeEnabled

    private init() {
        for name in [
            UIApplication.backgroundRefreshStatusDidChangeNotification, .NSProcessInfoPowerStateDidChange,
        ] {
            Task { [weak self] in
                for await _ in NotificationCenter.default.notifications(named: name).map({ _ in }) {
                    self?.status = UIApplication.shared.backgroundRefreshStatus
                    self?.savesPower = ProcessInfo.processInfo.isLowPowerModeEnabled
                }
            }
        }
    }

    /// What it means that iOS doesn't let the app. Nil if it does, and in Low Power Mode, which pauses
    /// it for every app and ends by itself.
    static func text(_ status: UIBackgroundRefreshStatus, savesPower: Bool) -> String? {
        let reason: String
        switch status {
        case .denied where !savesPower:
            reason = "To change that, turn on Background App Refresh in the Settings app: for this app, and "
                + "under General for the whole device."
        case .restricted:
            reason = "The restrictions of this device don't allow it, such as those of Screen Time or of an "
                + "organization that manages it."
        default: return nil
        }
        return "iOS doesn't let this app sync in the background. It sends and receives changes only while it "
            + "is open, and sends what it can when you leave it. \(reason)"
    }
}

/// Says so in the details and the settings of a graph that syncs.
struct BackgroundRefreshNote: View {
    let state: GraphSyncState?
    @Environment(\.openURL) private var openURL

    var body: some View {
        let refresh = BackgroundRefresh.shared
        if let state, state.isSynced, state.isConfigured, !state.isRetired, state.pausedSince == nil,
            let text = BackgroundRefresh.text(refresh.status, savesPower: refresh.savesPower)
        {
            Text(text).font(.callout).foregroundStyle(.secondary)
            if refresh.status == .denied, let settings = URL(string: UIApplication.openSettingsURLString) {
                Button("Open the Settings app") { openURL(settings) }
            }
        }
    }
}

/// Syncs the app's graphs on iOS, while any scene is in the foreground
/// (docs/storage-sync/processes-on-one-device.md, The iOS app). A Mac has the sync service for it.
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
            options: .app, graphs: AppGraphs.directory, deviceName: { [name = DeviceName.system] in DeviceName.chosen ?? name },
            program: "Nodal\(version.map { " \($0)" } ?? ""), \(device.systemName) \(device.systemVersion)",
            conditions: context.conditions)
        let finished = service.finishInterrupted()
        Task { [service] in
            await finished.value
            service.removals.takenBack.forEach(GraphSessions.shared.reopen)
            GraphSessions.shared.removalProblems = service.removals.problems
        }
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
