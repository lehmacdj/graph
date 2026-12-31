//
//  NodeContextMenu.swift
//  Nodal
//
//  Created by Devin Lehmacher on 11/1/25.
//

import SwiftUI

/// - Parameters:
///   - copyDataFilePath: nil if the node has no data.
///   - dataFileIsCopy: whether that is the path of a copy, and not of the graph's own file.
@ViewBuilder
func nodeMenuItems(
    nid: NID, copyDataFilePath: (() -> Void)?, dataFileIsCopy: Bool, transition: String?
) -> some View {
    Button {
        UIPasteboard.general.string = String(describing: nid)
    } label: {
        Label(String(describing: nid), systemImage: "link")
    }
    if let copyDataFilePath {
        Button(action: copyDataFilePath) {
            Label(
                dataFileIsCopy ? "Copy path of a read-only copy" : "Copy data file path",
                systemImage: "document")
        }
    }
    if let transition {
        if let url = URL(string: transition),
           url.scheme != nil {
            Button {
                UIApplication.shared.open(url)
            } label: {
                Label("Open in browser", systemImage: "safari")
            }
        }
        Button {
            UIPasteboard.general.string = transition
        } label: {
            Label("Copy transition", systemImage: "character")
        }
    }
}

/// Puts the path of a file with the node's data on the pasteboard.
@MainActor
func copyPath(of dataFile: @escaping () async throws -> URL) {
    perform({ UIPasteboard.general.string = try await dataFile().absoluteString }, as: "Can't copy the data")
}
