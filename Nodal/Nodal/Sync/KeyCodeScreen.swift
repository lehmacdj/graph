//
//  KeyCodeScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import LocalAuthentication
import SwiftUI
import UIKit
import UniformTypeIdentifiers

/// Holds the key code of a graph while it is shown, which is only after the user has authenticated.
@MainActor
@Observable
final class KeyCode {
    private(set) var code: String?
    private(set) var problem: String?

    @ObservationIgnored private let read: () async throws -> String
    @ObservationIgnored private let authenticate: () async throws -> Void
    @ObservationIgnored private var isAsking = false
    @ObservationIgnored private var isHidden = false

    init(
        read: @escaping () async throws -> String,
        authenticate: @escaping () async throws -> Void = KeyCode.authenticateOwner
    ) {
        self.read = read
        self.authenticate = authenticate
    }

    func show() async {
        if isAsking { return }
        isAsking = true
        defer { isAsking = false }
        problem = nil
        do {
            try await authenticate()
            // asking the user makes the app inactive, which hides the code too
            isHidden = false
            let code = try await read()
            if !isHidden { self.code = code }
        } catch let error as LAError where [.userCancel, .appCancel, .systemCancel].contains(error.code) {
            // it can be asked for again
        } catch {
            problem = describe(error)
        }
    }

    func hide() {
        code = nil
        isHidden = true
    }

    /// With Face ID, Touch ID or the device's passcode.
    static func authenticateOwner() async throws {
        try await LAContext().evaluatePolicy(
            .deviceOwnerAuthentication, localizedReason: "show the key code of this graph")
    }
}

/// Shows the code from which another device can get the graph's key
/// (docs/storage-sync-next/encryption.md).
struct KeyCodeScreen: View {
    static let advice = """
        Save the key code somewhere outside of iCloud, such as in a password manager or on paper. If every \
        copy of the key is lost, nobody can read the bucket any more: your devices keep what they have, but \
        the content of every file that no device holds is lost, and every change that only the bucket has. \
        Whoever has the code and access to the bucket can read the graph.
        """

    let settings: SyncSettings
    @State private var key: KeyCode
    @Environment(\.dismiss) private var dismiss
    @Environment(\.scenePhase) private var scenePhase

    init(settings: SyncSettings, key: KeyCode? = nil) {
        self.settings = settings
        _key = State(initialValue: key ?? KeyCode { try await settings.keyCode() })
    }

    var body: some View {
        NavigationStack {
            Form {
                Section {
                    if let code = key.code {
                        // a line ends only after a hyphen
                        Text(code.replacing("-", with: "-\u{200B}"))
                            .font(.title3.monospaced())
                            .privacySensitive()
                        Button("Copy", systemImage: "doc.on.doc") { Self.copy(code) }
                    } else {
                        if let problem = key.problem {
                            Text(settings.adapted(problem)).foregroundStyle(.red)
                        }
                        Button("Show the key code") { Task { await key.show() } }
                    }
                } header: {
                    Text(settings.name)
                } footer: {
                    Text(Self.advice)
                }
            }
            .navigationTitle("Key code")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .confirmationAction) { Button("Done") { dismiss() } }
            }
        }
        .task { await key.show() }
        // the picture of the app that the system keeps mustn't have it
        .onChange(of: scenePhase) { if scenePhase != .active { key.hide() } }
        .onDisappear { key.hide() }
    }

    /// Only on this device, and only for two minutes. Programs on a Mac that keep what was copied can have
    /// their own copy for longer, so the mark asks them to leave this out (http://nspasteboard.org).
    static func copy(_ code: String) {
        UIPasteboard.general.setItems(
            [[UTType.utf8PlainText.identifier: code, "org.nspasteboard.ConcealedType": ""]],
            options: [.localOnly: true, .expirationDate: Date.now + 120])
    }
}
