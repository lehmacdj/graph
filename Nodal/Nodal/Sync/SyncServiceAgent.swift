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

    /// Why this copy of the app leaves the service alone. Nil in the one that owns it, and only that one
    /// may call what changes the service or the link.
    static let refusal: String? = LaunchAgent.isOwned(byAppAt: Bundle.main.bundleURL)
        ? nil
        : """
            This copy of Nodal runs from \(Bundle.main.bundleURL.deletingLastPathComponent().path). Only \
            the one in /Applications turns the sync service on or off.
            """

    /// Also points the link that `ge sync` runs at the service.
    static func turnOn() async throws {
        try pointLink()
        do {
            try await Task.detached { try service.register() }.value
        } catch {
            // The link says that the service is installed, which it also is while it waits for approval.
            if ![.enabled, .requiresApproval].contains(status) { try removeLink() }
            throw error
        }
    }

    static func turnOff() async throws {
        try await service.unregister()
        try removeLink()
    }

    /// What `scripts/install.sh` starts the app with once it has replaced it.
    static let renewArgument = "renew-sync-service"

    /// Registers the service again if it is on, says what came of it, and exits, without a window.
    /// SMAppService.h asks for this after an update, else macOS may not start the new program, and only
    /// the app itself can do it. It exits with 3 if there is nothing to renew.
    static func renewAndExit() -> Never {
        Task {
            let (text, exitStatus) = await renew()
            print(text)
            exit(exitStatus)
        }
        dispatchMain()
    }

    private static func renew() async -> (String, Int32) {
        if let refusal { return (refusal, EXIT_FAILURE) }
        let toAllow = "macOS doesn't run it until you allow it under Login Items in System Settings"
        switch status {
        case .enabled: break
        case .requiresApproval: return (toAllow, 3)
        case .notRegistered: return ("off", 3)
        // SMAppService.h calls this an error, but macOS says it of a service that was never on, too
        case .notFound: return ("off, and macOS knows of none that was ever on", 3)
        @unknown default: return ("macOS says something unknown about it (status \(status.rawValue))", EXIT_FAILURE)
        }
        do {
            try await service.unregister()
            try await turnOn()
        } catch {
            if status == .requiresApproval { return (toAllow, EXIT_FAILURE) }
            return ("macOS didn't take the new version: \(describe(error))", EXIT_FAILURE)
        }
        return status == .enabled ? ("on", EXIT_SUCCESS) : (toAllow, EXIT_FAILURE)
    }

    /// The link can still point into another copy of the app.
    static func updateLinkOnLaunch() async {
        // not as the host of unit tests, which must never touch the agent or the link
        guard ProcessInfo.processInfo.environment["XCTestConfigurationFilePath"] == nil else { return }
        guard refusal == nil, status == .enabled else { return }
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

    private static func removeLink() throws {
        try ProgramLink.remove(ProgramLink.defaultURL, ifInside: Bundle.main.bundleURL)
    }
}
#endif

/// Turns on what syncs a graph while the app is closed, for one that begins to sync. iOS has nothing
/// like it.
enum SyncServiceStart {
    /// What is said before. Nil if there is nothing to turn on.
    static var announcement: String? {
        #if targetEnvironment(macCatalyst)
        if let refusal = SyncServiceAgent.refusal { return refusal }
        if SyncServiceAgent.status == .enabled { return nil }
        return """
            This also turns on the sync service, which syncs all your graphs in the background, also while \
            Nodal is closed. macOS can ask you to allow it.
            """
        #else
        return nil
        #endif
    }

    /// - Returns: what came of it. Nil if there was nothing to turn on.
    static func turnOn() async -> String? {
        #if targetEnvironment(macCatalyst)
        // not as the host of unit tests, which must never touch the agent or the link
        guard ProcessInfo.processInfo.environment["XCTestConfigurationFilePath"] == nil else { return nil }
        if let refusal = SyncServiceAgent.refusal { return refusal }
        if SyncServiceAgent.status == .enabled { return nil }
        var problem: (any Error)?
        do { try await SyncServiceAgent.turnOn() } catch { problem = error }
        // macOS also refuses the registration of one that waits for this
        if SyncServiceAgent.status == .requiresApproval {
            return """
                The sync service is installed, but macOS doesn't run it until you allow it under Login \
                Items in System Settings.
                """
        }
        guard let problem else { return "Turned on the sync service" }
        return """
            The sync service couldn't be turned on, so nothing syncs on this Mac yet. "Turn on" in the \
            sync settings tries again: \(describe(problem))
            """
        #else
        return nil
        #endif
    }
}
