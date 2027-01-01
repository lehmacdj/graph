//
//  SyncActionScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import SwiftUI

/// Shows an action of the sync settings: what it does, how far it is, what it asks and how it ended.
struct SyncActionScreen: View {
    let settings: SyncSettings
    let action: SyncAction
    @State private var showsKeyCode = false
    @State private var typedName = ""

    var body: some View {
        NavigationStack {
            Form {
                if action.phase == .explained {
                    Section {
                        Text(action.explanation ?? "")
                        if action.offersKeyCodeFirst { Button("Show the key code…") { showsKeyCode = true } }
                    }
                    Section {
                        ForEach(action.choices) { choice in
                            Button(choice.label, role: choice.isDestructive ? .destructive : nil) {
                                action.start(choice)
                            }
                        }
                    }
                } else {
                    if !action.lines.isEmpty {
                        Section {
                            ForEach(Array(action.lines.enumerated()), id: \.offset) { _, line in
                                Text(line).textSelection(.enabled)
                            }
                        }
                    }
                    Section { state }
                    if action.phase == .running { LargeFilesSection(settings: settings) }
                }
                if action.offersKeyCode, action.phase == .done {
                    Section {
                        Button("Show the key code…") { showsKeyCode = true }
                    } footer: {
                        Text("\(KeyCodeScreen.advice) You can also do this later, in the sync settings.")
                    }
                }
            }
            .navigationTitle(action.title)
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                if action.phase == .explained {
                    ToolbarItem(placement: .cancellationAction) { Button("Cancel", action: close) }
                } else if action.phase.isEnd {
                    ToolbarItem(placement: .confirmationAction) { Button("Done", action: close) }
                }
            }
        }
        .interactiveDismissDisabled(action.phase != .explained && !action.phase.isEnd)
        .onChange(of: action.phase) {
            typedName = ""
            if action.phase == .declined { close() }
        }
        // with its window, for example: a request to retire a device lasts only as long as someone waits
        .onDisappear { action.stop() }
        .sheet(isPresented: $showsKeyCode) { KeyCodeScreen(settings: settings) }
    }

    private func close() { settings.action = nil }

    private func buttons(_ choices: [String]) -> some View {
        ForEach(Array(choices.enumerated()), id: \.offset) { i, choice in
            Button(choice) { action.reply(i) }
        }
    }

    @ViewBuilder private var state: some View {
        switch action.phase {
        case .explained, .declined:
            EmptyView()
        case .running:
            HStack(spacing: 12) {
                ProgressView()
                Text(action.isStopping ? "Stopping…" : action.progress ?? "Working…")
            }
            Button("Stop") { action.stop() }.disabled(action.isStopping)
        case .asking(let question, let choices):
            Text(question).textSelection(.enabled)
            buttons(choices)
            Button("Cancel", role: .cancel) { action.reply(nil) }
        case .askingForName(let question, let name, let others):
            Text(question).textSelection(.enabled)
            buttons(others)
            TextField("Type “\(name)” to delete it", text: $typedName)
                .autocorrectionDisabled()
                .textInputAutocapitalization(.never)
            Button("Delete for good", role: .destructive) { action.reply(name: typedName) }
                .disabled(!action.isAskedFor(name: typedName))
            Button("Cancel", role: .cancel) { action.reply(nil) }
        case .done:
            Label("Done", systemImage: "checkmark.circle.fill").foregroundStyle(.green)
        case .interrupted(let text):
            Text(text).textSelection(.enabled)
        case .failed(let text):
            Text(text).foregroundStyle(.red).textSelection(.enabled)
        }
    }
}
