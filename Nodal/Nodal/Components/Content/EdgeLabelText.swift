//
//  EdgeLabelText.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/23/26.
//

import SwiftUI

/// A label's text, or the id of its node if its text isn't known, with a cloud if the text is only
/// elsewhere, and a badge if its name is in conflict.
struct EdgeLabelText: View {
    let label: EdgeLabel
    /// What comes before a text, but not before an id, as in `ge`.
    var prefix = ""

    var body: some View {
        if label.isInConflict {
            HStack(spacing: 4) {
                text
                Image(systemName: "exclamationmark.triangle")
                    .foregroundStyle(.orange)
                    .accessibilityLabel("name in conflict")
            }
        } else {
            text
        }
    }

    @ViewBuilder
    private var text: some View {
        if label.isTextKnown {
            Text(prefix + label.text)
        } else {
            HStack(spacing: 4) {
                Text(label.text)
                    .monospaced()
                if label.missingText != nil {
                    Image(systemName: "icloud.and.arrow.down")
                        .accessibilityLabel("text not on this device")
                }
            }
            .foregroundStyle(.secondary)
        }
    }
}
