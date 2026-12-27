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

/// The launch agent of the sync service that the Mac Catalyst build embeds (`graph-syncd.app` at
/// `Contents/Helpers`, its plist in `Contents/Library/LaunchAgents`). The user turns it on and off in
/// the sync settings.
enum SyncServiceAgent {
    private static var service: SMAppService { .agent(plistName: LaunchAgent.plistName) }

    static var status: SMAppService.Status { service.status }

    /// Also points the link that `ge sync` runs at the service.
    static func turnOn() async throws {
        try pointLink()
        try await Task.detached { try service.register() }.value
    }

    static func turnOff() async throws {
        try await service.unregister()
        try ProgramLink.remove(ProgramLink.defaultURL, ifInside: Bundle.main.bundleURL)
    }

    /// The app can have been moved since the service was turned on.
    static func updateLinkOnLaunch() async {
        // not as the host of unit tests, which must never touch the agent or the link
        guard ProcessInfo.processInfo.environment["XCTestConfigurationFilePath"] == nil else { return }
        guard status == .enabled else { return }
        do {
            try pointLink()
        } catch {
            logError("can't update the link to the sync service: \(describe(error))")
        }
    }

    private static func pointLink() throws {
        try ProgramLink.point(
            ProgramLink.defaultURL, at: Bundle.main.bundleURL.appending(path: LaunchAgent.embeddedProgram))
    }
}
#endif
