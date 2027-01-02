//
//  RowSearch.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/1/27.
//

import Foundation
import Observation

/// The words that the user typed to find rows. A row is found if each of them occurs in a text that it
/// shows: its label, or a tag with its `#`.
struct RowFilter: Hashable, Sendable {
    let words: [String]

    /// A `#` alone is the beginning of a tag, and would find every one.
    init(_ typed: String) {
        words = typed.split(whereSeparator: \.isWhitespace).map(String.init).filter { $0 != "#" }
    }

    var isEmpty: Bool { words.isEmpty }

    func words(in text: String) -> Set<String> {
        Set(words.filter { text.localizedStandardContains($0) })
    }

    /// Whether each text with one of these words has one of the other's too.
    func narrows(_ other: RowFilter) -> Bool {
        !isEmpty && words.allSatisfy { !other.words(in: $0).isEmpty }
    }

    /// The node's sections with the rows that are found, in the same order.
    /// - Parameter tags: of the nodes, those with one of the words.
    @MainActor
    func sections(of state: NodeState, tags: [NID: Set<EdgeLabel>] = [:]) -> [NodeState.ListSection] {
        // a node can have thousands of links, but few labels and tags
        var found: [String: Set<String>] = [:]
        func words(in text: String) -> Set<String> {
            if let words = found[text] { return words }
            let words = self.words(in: text)
            found[text] = words
            return words
        }
        func isFound(_ row: AnyTransitionVM) -> Bool {
            let title = row.isTag ? row.tagNames.map(\.shownAsTag) : [row.transition.shownName]
            let texts = title + (tags[row.destinationNid] ?? []).map(\.shownAsTag)
            return texts.reduce(into: Set()) { $0.formUnion(words(in: $1)) }.isSuperset(of: self.words)
        }
        return state.sections
            .map { NodeState.ListSection(title: $0.title, rows: $0.rows.filter(isFound)) }
            .filter { !$0.rows.isEmpty }
    }
}

/// What the user looks for among the rows of a node.
@MainActor
@Observable
final class RowSearch {
    /// How far the tags are known. A row knows its own only once it was on the screen.
    enum TagReading {
        /// They come so soon that the rows before stay until then, and don't move twice.
        case begun
        case slow
        case done
        case incomplete
    }

    struct Result {
        let sections: [NodeState.ListSection]
        let tagReading: TagReading
    }

    var typed = "" {
        didSet {
            if filter.narrows(tagFilter) { return }
            (tagFilter, tags, tagReading) = (filter, [:], .begun)
            tagReadings += 1
        }
    }
    var filter: RowFilter { RowFilter(typed) }

    /// Nil without a filter, and until there is something to show for the first one.
    private(set) var result: Result?

    /// What `tags` were read for. They are enough for each filter that narrows it.
    private var tagFilter = RowFilter("")
    private var tags: [NID: Set<EdgeLabel>] = [:]
    private var tagReading = TagReading.begun
    /// Changes whenever `readTags(of:)` has to begin again.
    private(set) var tagReadings = 0
    /// How long the result waits for the tags before it shows what the links alone find.
    @ObservationIgnored var patience = Duration.milliseconds(600)

    /// Keeps the result up to date. Worked out in the body of a view, it would have the view follow
    /// every row, which takes long for thousands.
    func followRows(of node: some NodeVM) async {
        for await _ in Observations({ _ = (self.typed, self.tags, self.tagReading, node.state) }) {
            if filter.isEmpty {
                result = nil
            } else if tagReading != .begun, let state = node.state.loaded {
                result = Result(sections: filter.sections(of: state, tags: tags), tagReading: tagReading)
            }
        }
    }

    /// Keeps the tags up to date for the filter as it is now, and those that narrow it.
    func readTags(of node: some NodeVM) async {
        let filter = tagFilter
        if filter.isEmpty { return }
        let timeout = Task {
            try await Task.sleep(for: patience)
            if tagReading == .begun { tagReading = .slow }
        }
        defer { timeout.cancel() }
        do {
            // most often another key follows
            try await Task.sleep(for: .milliseconds(150))
            for try await found in await node.tagUpdates(where: { !filter.words(in: $0.shownAsTag).isEmpty }) {
                (tags, tagReading) = (found.tags, found.isComplete ? .done : .incomplete)
            }
        } catch is CancellationError {
            // the user typed something else, or left
        } catch {
            logError(error)
            tagReading = .incomplete
        }
    }
}
