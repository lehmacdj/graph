//
//  EdgeLabelText.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/23/26.
//

import SwiftUI

/// A label's text, or the id of its node if its text isn't known, with a badge if its name is in
/// conflict.
struct EdgeLabelText: View {
    let label: EdgeLabel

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
            Text(label.text)
        } else {
            Text(label.text)
                .monospaced()
                .foregroundStyle(.secondary)
        }
    }
}
