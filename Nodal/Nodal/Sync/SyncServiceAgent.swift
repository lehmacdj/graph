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

/// The `graph-syncd` launch agent embedded in the Mac Catalyst build
/// (`Contents/Library/LaunchAgents/io.github.lehmacdj.graph-syncd.plist`, running
/// `Contents/MacOS/graph-syncd`), registered with `SMAppService` (docs/storage-sync.md, Installing
/// the service).
enum SyncServiceAgent {
    static var service: SMAppService {
        SMAppService.agent(plistName: LaunchAgent.plistName)
    }

    /// The executable embedded in the app, for configuring the service from a terminal.
    static var executable: URL {
        Bundle.main.bundleURL.appending(path: "Contents/MacOS/graph-syncd")
    }

    /// The plist of a standalone install (`graph-syncd install`); with it the app doesn't register
    /// its own copy, since both use the same launchd label.
    static var standalonePlist: URL {
        LaunchAgent.userAgentsDirectory.appending(path: LaunchAgent.plistName)
    }

    static var isInstalledStandalone: Bool {
        FileManager.default.fileExists(atPath: standalonePlist.path)
    }

    static var statusDescription: String {
        if isInstalledStandalone {
            return "installed separately (\(standalonePlist.path))"
        }
        switch service.status {
        case .notRegistered: return "not registered"
        case .enabled: return "registered"
        case .requiresApproval: return "waiting for approval in System Settings › General › Login Items"
        case .notFound: return "not found in the app (\(LaunchAgent.plistName))"
        @unknown default: return "unknown (\(service.status.rawValue))"
        }
    }

    struct InstalledStandalone: Error, CustomStringConvertible {
        var description: String {
            "graph-syncd is already installed separately (\(SyncServiceAgent.standalonePlist.path)); "
                + "run `graph-syncd uninstall` first to use the copy in the app"
        }
    }

    /// Registers the embedded agent; macOS then asks the user to allow it under Login Items.
    static func register() throws {
        guard !isInstalledStandalone else { throw InstalledStandalone() }
        try service.register()
        if service.status == .requiresApproval {
            SMAppService.openSystemSettingsLoginItems()
        }
    }

    static func unregister() async throws {
        try await service.unregister()
    }
}
#endif
