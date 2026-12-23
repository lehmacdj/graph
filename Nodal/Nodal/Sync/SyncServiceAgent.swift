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
/// `Contents/Helpers`, its plist in `Contents/Library/LaunchAgents`). The service is a stub until the
/// new sync engine is built, so the app doesn't register it, and unregisters what an earlier build
/// registered.
enum SyncServiceAgent {
    static func unregisterOnLaunch() async {
        // not as the host of unit tests, which must never touch the agent or the link
        guard ProcessInfo.processInfo.environment["XCTestConfigurationFilePath"] == nil else { return }
        let service = SMAppService.agent(plistName: LaunchAgent.plistName)
        do {
            if [.enabled, .requiresApproval].contains(service.status) {
                try await service.unregister()
            }
            try ProgramLink.remove(ProgramLink.defaultURL, ifInside: Bundle.main.bundleURL)
        } catch {
            logError("can't unregister the sync service: \(error)")
        }
    }
}
#endif
