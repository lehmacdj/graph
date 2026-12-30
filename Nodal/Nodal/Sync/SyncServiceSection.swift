//
//  SyncServiceSection.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

#if targetEnvironment(macCatalyst)
import ServiceManagement
import SwiftUI

/// Whether macOS runs the sync service, which syncs all graphs, also while the app is closed.
struct SyncServiceSection: View {
    @State private var status = SyncServiceAgent.status
    @State private var isWorking = false
    @State private var problem: String?
    @Environment(\.scenePhase) private var scenePhase

    var body: some View {
        Section {
            if let refusal = SyncServiceAgent.refusal {
                Text(refusal)
            } else {
                controls
            }
        } header: {
            Text("Sync service")
        } footer: {
            Text("It syncs all your graphs in the background, also while Nodal is closed.")
        }
        .disabled(isWorking)
        // the user can have been in System Settings
        .onChange(of: scenePhase) { status = SyncServiceAgent.status }
    }

    @ViewBuilder private var controls: some View {
        Text(Self.text(status))
        if let problem { Text(problem).foregroundStyle(.red).textSelection(.enabled) }
        if status == .requiresApproval {
            Button("Open Login Items in System Settings") { SMAppService.openSystemSettingsLoginItems() }
        }
        if [.enabled, .requiresApproval].contains(status) {
            Button("Turn off") { change { try await SyncServiceAgent.turnOff() } }
        } else {
            Button("Turn on") { change { try await SyncServiceAgent.turnOn() } }
        }
    }

    static func text(_ status: SMAppService.Status) -> String {
        switch status {
        case .enabled: "Installed. macOS runs it whenever you are logged in."
        case .requiresApproval: "Installed, but macOS doesn't run it until you allow it in System Settings."
        case .notRegistered, .notFound: "Not installed, so nothing syncs on this Mac."
        @unknown default: "macOS says something about it that this version doesn't know (status \(status.rawValue))."
        }
    }

    private func change(_ work: @escaping () async throws -> Void) {
        isWorking = true
        problem = nil
        Task {
            do {
                try await work()
            } catch {
                problem = describe(error)
            }
            status = SyncServiceAgent.status
            isWorking = false
        }
    }
}
#endif
