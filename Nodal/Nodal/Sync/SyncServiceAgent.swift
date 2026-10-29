//
//  SyncServiceAgent.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/21/26.
//

#if targetEnvironment(macCatalyst)
import Foundation
import ServiceManagement
import SyncService

/// The sync service embedded in the Mac Catalyst build: `graph-syncd.app` at
/// `Contents/Helpers/graph-syncd.app` and its launch agent plist in `Contents/Library/LaunchAgents`,
/// registered with `SMAppService` (docs/storage-sync.md, Installing the service). The service comes
/// only with the app; the app keeps the `program` link, through which `ge sync` runs it, pointing at
/// its embedded copy.
enum SyncServiceAgent {
    static var service: SMAppService {
        SMAppService.agent(plistName: LaunchAgent.plistName)
    }

    /// The embedded executable.
    static var executable: URL {
        Bundle.main.bundleURL.appending(path: LaunchAgent.embeddedProgram)
    }

    /// The service's configuration and credentials, as `graph-syncd` uses them.
    static var context: ServiceContext {
        .system()
    }

    /// Whether the user turned the service off in the app; it then isn't registered on launch.
    private static let turnedOffKey = "syncService.turnedOff"

    static var statusDescription: String {
        switch service.status {
        case .notRegistered: return "Off"
        case .enabled: return "On"
        case .requiresApproval: return "Waiting for approval in System Settings › General › Login Items"
        case .notFound: return "Not found in the app (\(LaunchAgent.plistName))"
        @unknown default: return "Unknown (\(service.status.rawValue))"
        }
    }

    /// At launch: registers the agent unless the user turned it off, and points the `program` link
    /// at the embedded copy while it is registered.
    static func registerOnLaunch() {
        // not as the host of unit tests, which must never install an agent or touch the link
        guard ProcessInfo.processInfo.environment["XCTestConfigurationFilePath"] == nil else { return }
        guard !UserDefaults.standard.bool(forKey: turnedOffKey) else { return }
        do {
            if service.status == .notRegistered {
                try service.register()
            }
            guard [.enabled, .requiresApproval].contains(service.status) else { return }
            try ProgramLink.point(ProgramLink.defaultURL, at: executable)
        } catch {
            logError("can't register the sync service: \(error)")
        }
    }

    /// Registers the embedded agent; macOS then asks the user to allow it under Login Items.
    static func turnOn() throws {
        UserDefaults.standard.set(false, forKey: turnedOffKey)
        try service.register()
        try ProgramLink.point(ProgramLink.defaultURL, at: executable)
        if service.status == .requiresApproval {
            SMAppService.openSystemSettingsLoginItems()
        }
    }

    /// Unregisters the agent and removes the `program` link if it points into this app.
    static func turnOff() async throws {
        UserDefaults.standard.set(true, forKey: turnedOffKey)
        try await service.unregister()
        try ProgramLink.remove(ProgramLink.defaultURL, ifInside: Bundle.main.bundleURL)
    }
}
#endif
