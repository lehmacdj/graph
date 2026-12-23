//
//  EdgeLabelText.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/23/26.
//

import SwiftUI

/// A label's text, or the id of its node if its text isn't known.
struct EdgeLabelText: View {
    let label: EdgeLabel

    var body: some View {
        if label.isTextKnown {
            Text(label.text)
        } else {
            Text(label.text)
                .monospaced()
                .foregroundStyle(.secondary)
        }
    }
}
