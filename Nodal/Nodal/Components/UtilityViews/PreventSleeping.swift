//
//  PreventSleeping.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/22/25.
//

import SwiftUI

struct PreventSleeping: ViewModifier {
    var isActive = true

    func body(content: Content) -> some View {
        // Not `onChange(of: isActive)`: SwiftUI skips its action when the
        // value changes several times between two frames, which leaves the
        // timer at an old value.
        content.background {
            if isActive {
                Color.clear
                    .onAppear { UIApplication.shared.isIdleTimerDisabled = true }
                    .onDisappear { UIApplication.shared.isIdleTimerDisabled = false }
            }
        }
    }
}

extension View {
    func preventSleeping() -> some View {
        modifier(PreventSleeping())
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
