//
//  DataViews.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import GraphLogStore
import SwiftUI
import UniformTypeIdentifiers

extension Data {
    /// The text that this is, if it is one. With the character U+0000 it isn't, as in `ge`.
    var text: String? {
        guard let text = String(data: self, encoding: .utf8), !text.unicodeScalars.contains("\0") else {
            return nil
        }
        return text
    }
}

/// A whole text, to read and select. `Text` would lay out all of a long one at once.
struct TextDataView: UIViewRepresentable {
    let text: String

    func makeUIView(context: Context) -> UITextView {
        let view = UITextView()
        view.isEditable = false
        view.alwaysBounceVertical = true
        view.font = .preferredFont(forTextStyle: .body)
        view.adjustsFontForContentSizeCategory = true
        view.textContainerInset = UIEdgeInsets(top: 16, left: 12, bottom: 16, right: 12)
        return view
    }

    func updateUIView(_ view: UITextView, context: Context) {
        if view.text != text { view.text = text }
    }
}

/// What is known of data without showing it.
struct DataDescription: Equatable, Sendable {
    /// The type that the graph states.
    let type: MediaType?
    let size: UInt64

    /// Such as "PDF document, 2 MB".
    var text: String {
        let kind = type.map { UTType(mimeType: $0.description)?.localizedDescription ?? $0.description }
        return "\(kind ?? "Unknown kind"), \(Self.text(ofSize: size))"
    }

    static func text(ofSize size: UInt64) -> String {
        Int64(size).formatted(.byteCount(style: .file))
    }
}
