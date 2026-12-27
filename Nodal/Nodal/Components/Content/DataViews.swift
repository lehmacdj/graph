//
//  DataViews.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import GraphLogStore
import SwiftUI
import UniformTypeIdentifiers

/// Reads what is to be shown of data, and shows it with `content`.
struct ShownDataView<Content: View>: View {
    let data: LocalData
    let detail: ShownData.Detail
    @ViewBuilder let content: (ShownData) -> Content
    @State private var shown: Loading<ShownData> = .loading

    var body: some View {
        Suspense(shown) { content($0) }
            .task(id: data) {
                let result: Loading<ShownData>
                do {
                    result = .loaded(try await DataReader.shared.read(data, detail))
                } catch {
                    result = .failed(error)
                }
                // else there is newer data, which another task reads
                if !Task.isCancelled { shown = result }
            }
    }
}

/// A text to read, and above it a note if it is only the first part of the data.
struct TextScreen: View {
    let text: String
    let wholeSize: UInt64?

    var body: some View {
        VStack(spacing: 0) {
            if let wholeSize {
                Text("""
                    This is only the first part: \(DataDescription.text(ofSize: UInt64(text.utf8.count))) \
                    of \(DataDescription.text(ofSize: wholeSize)).
                    """)
                    .font(.footnote)
                    .foregroundStyle(.secondary)
                    .padding(8)
                Divider()
            }
            TextDataView(text: text)
        }
    }
}

/// A text to read and select. `Text` would lay out all of a long one at once.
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
