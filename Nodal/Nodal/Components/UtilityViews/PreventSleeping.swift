//
//  PreventSleeping.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/22/25.
//

import GraphSync
import SwiftUI

/// The views that prevent sleeping. The system has only one switch for all of them.
@MainActor
private enum IdleTimer {
    static var views: Set<UUID> = [] {
        didSet { UIApplication.shared.isIdleTimerDisabled = !views.isEmpty }
    }
}

struct PreventSleeping: ViewModifier {
    let isActive: Bool
    @State private var id = UUID()

    func body(content: Content) -> some View {
        // Not `onChange(of: isActive)`: SwiftUI skips its action when the
        // value changes several times between two frames, which leaves the
        // timer at an old value.
        content.background {
            if isActive {
                Color.clear
                    .onAppear { IdleTimer.views.insert(id) }
                    .onDisappear { IdleTimer.views.remove(id) }
            }
        }
    }
}

extension GraphSyncState {
    /// Whether the user waits for all files of the graph. Not while they wait for power themselves: what
    /// arrives then doesn't keep the screen on.
    var isWaitingForAllFiles: Bool { keepsAllFiles && activity.waitingForPower == nil }
}

/// The app downloads files only while it is in the foreground, which ends when the screen goes off.
struct PreventSleepingWhileReceiving: ViewModifier {
    let isAwaited: Bool
    /// How long nothing may arrive: a lost connection can keep files on their way for hours.
    var patience = Duration.seconds(120)
    @Environment(GraphSyncStatus.self) private var status: GraphSyncStatus?
    @State private var isReceiving = false

    func body(content: Content) -> some View {
        let files = isAwaited ? status?.state?.activity.receiving : nil
        content
            .preventSleeping(isReceiving)
            .task(id: files) {
                isReceiving = files != nil
                try? await Task.sleep(for: patience)
                if !Task.isCancelled { isReceiving = false }
            }
    }
}

extension View {
    /// Prevents sleeping while files of the open graph arrive, if the user waits for them. Not on a
    /// Mac, where the sync service downloads them.
    @ViewBuilder func preventSleepingWhileReceiving(_ isAwaited: Bool) -> some View {
        #if targetEnvironment(macCatalyst)
        self
        #else
        modifier(PreventSleepingWhileReceiving(isAwaited: isAwaited))
        #endif
    }

    /// Prevents sleeping while `shouldPreventSleeping` is true.
    ///
    /// Toggling this must not add or remove the modifier conditionally: that
    /// changes the structural identity of the view, recreating it and
    /// discarding its state (e.g. the zoom and scroll position of an image).
    func preventSleeping(_ shouldPreventSleeping: Bool) -> some View {
        modifier(PreventSleeping(isActive: shouldPreventSleeping))
    }
}
