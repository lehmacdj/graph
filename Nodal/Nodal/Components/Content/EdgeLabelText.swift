//
//  EdgeLabelText.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/23/26.
//

import GraphLog
import GraphLogStore
import SwiftUI

/// A label's text, or the id of its node if its text isn't known, with a cloud if the text is only
/// elsewhere, and a badge if its name is in conflict. A system label has a symbol, so that it doesn't
/// look like one that the user typed.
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
        if let symbol = label.systemSymbol {
            HStack(spacing: 4) {
                Image(systemName: symbol)
                    .accessibilityHidden(true)
                Text(prefix + label.shownName)
            }
            .foregroundStyle(Color.secondary)
        } else if label.isTextKnown {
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

extension EdgeLabel {
    /// By the names in the program's table, which stay the same if the user renames a label.
    private static let symbolsByName = [
        ".": "smallcircle.filled.circle",
        "name": "textformat",
        "description": "text.alignleft",
        "favorites": "star",
        "worse": "xmark.bin.fill",
        "merged-into": "arrow.triangle.merge",
        "kind-of": "list.bullet.indent",
    ]

    private static let symbols: [NodeID: String] = Dictionary(
        uniqueKeysWithValues: GraphLogStore.SystemNodes.all.filter(\.isLabel).map {
            ($0.id, symbolsByName[$0.name] ?? "gearshape")
        })

    /// Nil unless it is a system label, which its node says, never its text.
    var systemSymbol: String? {
        if case .node(let node)? = identity { Self.symbols[node] } else { nil }
    }

    /// What the app shows it by. A path needs `text` instead.
    var shownName: String {
        identity == .node(GraphLogStore.SystemNodes.member) && text == "." ? "member" : text
    }

    /// An id has no `#`, as in `ge`.
    var shownAsTag: String { (isTextKnown ? "#" : "") + shownName }
}
