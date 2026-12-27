//
//  LinkForTransition.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/19/22.
//

import GraphLogStore
import SwiftUI

struct LabelEditor: View {
    @State var label: String
    @Binding var displayed: Bool
    let action: (String) -> ()

    var body: some View {
        HStack {
            TextField("Label", text: $label)
            Button("Cancel", role: .cancel) {
                displayed = false
            }
            // without applying this button style the button takes over the entire row via List's behavior
            .buttonStyle(BorderlessButtonStyle())
            Button("Confirm") {
                action(label)
                displayed = false
            }
            // without applying this button style the button takes over the entire row via List's behavior
            .buttonStyle(BorderlessButtonStyle())
        }
    }
}

/// A write that the graph refused or that failed, shown until dismissed.
struct WriteProblem {
    let title: String
    let message: String
}

extension View {
    /// Shows `problem` until it is dismissed.
    func writeProblemAlert(_ problem: Binding<WriteProblem?>) -> some View {
        alert(
            problem.wrappedValue?.title ?? "",
            isPresented: Binding(
                get: { problem.wrappedValue != nil },
                set: { if !$0 { problem.wrappedValue = nil } }
            ),
            actions: { Button("OK") { problem.wrappedValue = nil } },
            message: { Text(problem.wrappedValue?.message ?? "") }
        )
    }

    /// While `isPresented`, asks for the name of a tag and adds it with `addTag`; a failure is
    /// reported in `problem`.
    func addTagAlert(
        isPresented: Binding<Bool>,
        problem: Binding<WriteProblem?>,
        addTag: @escaping (String) async throws -> Void
    ) -> some View {
        modifier(AddTagAlert(isPresented: isPresented, problem: problem, addTag: addTag))
    }
}

/// Runs a write, reporting a failure in `problem` under `title`.
@MainActor
func perform(
    _ write: @escaping () async throws -> Void,
    reportingTo problem: Binding<WriteProblem?>,
    as title: String
) {
    WriteNotices.shared.run {
        do {
            try await write()
        } catch is CancellationError {
            // the user stopped waiting
        } catch {
            problem.wrappedValue = WriteProblem(title: title, message: describe(error))
        }
    }
}

/// A link or a tag that the user takes away.
struct Removal {
    /// "link" or "tag".
    let what: String
    /// The node that it leads to, as the user sees it.
    var node = "this node"
    let remove: @MainActor (_ evenIfLost: Bool) async throws -> Void

    /// Takes it away. If the node would be lost, puts the removal in `question` instead, for
    /// ``SwiftUICore/View/removalAlert(_:problem:)`` to ask first.
    @MainActor
    func begin(asking question: Binding<Removal?>, reportingTo problem: Binding<WriteProblem?>) {
        perform(
            {
                do {
                    try await remove(false)
                } catch GraphEditError.wouldBeLost {
                    question.wrappedValue = self
                }
            }, reportingTo: problem, as: "Can't remove the \(what)")
    }
}

/// For a menu: a button for each tag of a node, which takes it away.
struct RemoveTagButtons: View {
    let tags: [EdgeLabel]
    let remove: @MainActor (_ tag: EdgeLabel, _ evenIfLost: Bool) async throws -> Void
    @Binding var removal: Removal?
    @Binding var problem: WriteProblem?

    var body: some View {
        ForEach(tags, id: \.self) { tag in
            Button((tag.isTextKnown ? "#" : "") + tag.shownName, role: .destructive) {
                Removal(what: "tag") { try await remove(tag, $0) }
                    .begin(asking: $removal, reportingTo: $problem)
            }
        }
    }
}

extension View {
    /// Asks whether to take away the last way to a node.
    func removalAlert(_ removal: Binding<Removal?>, problem: Binding<WriteProblem?>) -> some View {
        alert(
            "Remove the last way to \(removal.wrappedValue?.node ?? "")?",
            isPresented: Binding(
                get: { removal.wrappedValue != nil }, set: { if !$0 { removal.wrappedValue = nil } }),
            presenting: removal.wrappedValue
        ) { removal in
            Button("Remove", role: .destructive) {
                perform({ try await removal.remove(true) }, reportingTo: problem, as: "Can't remove the \(removal.what)")
            }
            Button("Cancel", role: .cancel) {}
        } message: { removal in
            Text("""
                Nothing else leads to it from the start of the graph or from a tag. The node and its \
                data stay in the graph. To find it again, use the command "gc" in ge.
                """)
        }
    }
}

private struct AddTagAlert: ViewModifier {
    @Binding var isPresented: Bool
    @Binding var problem: WriteProblem?
    let addTag: (String) async throws -> Void
    @State private var name = ""

    func body(content: Content) -> some View {
        content.alert("Add tag", isPresented: $isPresented) {
            TextField("Tag", text: $name)
                .textInputAutocapitalization(.never)
                .autocorrectionDisabled()
            Button("Cancel", role: .cancel) { name = "" }
            Button("Add") {
                let tag = name.trimmingCharacters(in: .whitespacesAndNewlines)
                name = ""
                guard !tag.isEmpty else { return }
                perform({ try await addTag(tag) }, reportingTo: $problem, as: "Can't add the tag")
            }
            .disabled(name.trimmingCharacters(in: .whitespacesAndNewlines).isEmpty)
        }
    }
}

@MainActor
struct TransitionCell: View {
    @State var vm: AnyTransitionVM
    @State var addingTag = false
    @State var writeProblem: WriteProblem?
    @State private var removal: Removal?

    init(_ transitionVM: AnyTransitionVM) {
        _vm = State(wrappedValue: transitionVM)
    }

    private func toggleFavorite() {
        perform(vm.toggleFavorite, reportingTo: $writeProblem, as: "Can't change the favorites")
    }

    private func toggleWorse() {
        perform(vm.toggleWorse, reportingTo: $writeProblem, as: "Can't change the worse links")
    }

    /// Whether tapping asks for the data. Data in conflict isn't here either, but the node says so.
    private var isRemote: Bool {
        guard case .loaded(.cloudFile) = vm.thumbnail else { return false }
        return vm.facts?.conflict == nil
    }

    @ViewBuilder
    var thumbnail: some View {
        Suspense(vm.thumbnail) { loadingThumbnail in
            switch loadingThumbnail {
            case .noThumbnail:
                EmptyView()
            case .cloudFile:
                if isRemote { Image(systemName: "cloud") }
            case .largeCloudFile(let size):
                Label(DataDescription.text(ofSize: size), systemImage: "cloud")
                    .font(.caption)
                    .foregroundStyle(.secondary)
            case .thumbnail(let loadingThumbnail):
                Suspense(loadingThumbnail) { thumbnail in
                    Image(uiImage: thumbnail)
                        .resizable()
                        .aspectRatio(contentMode: .fit)
                }
                .frame(height: 120)
            }
        }
    }

    @ViewBuilder
    var cellButton: some View {
        // the row of a tag is there to open it
        if isRemote && !vm.isTag {
            Button(role: .none) {
                vm.fetchThumbnail()
            } label: {
                content
            }
        } else {
            NavigationLink(value: vm.destination.nav) {
                content
            }
        }
    }

    @ViewBuilder
    var tags: some View {
        Suspense(vm.tags) { tags in
            ForEach(tags, id: \.self) { tag in
                EdgeLabelText(label: tag, prefix: "#")
                    .pillStyled()
            }
        }
    }

    @ViewBuilder
    var badges: some View {
        if let facts = vm.facts {
            if facts.conflict != nil {
                badge("data in conflict", systemImage: "exclamationmark.triangle")
            }
            if facts.isReappearedStub {
                badge("merged, has new changes", systemImage: "arrow.triangle.merge")
            }
        }
    }

    private func badge(_ text: String, systemImage: String) -> some View {
        Label(text, systemImage: systemImage)
            .labelStyle(.iconOnly)
            .foregroundStyle(.orange)
            .accessibilityLabel(text)
    }

    @ViewBuilder
    var timestamp: some View {
        Suspense(vm.timestamp) { timestamp in
            if let timestamp {
                TimestampView(timestamp: timestamp)
                    .pillStyled()
            }
        } placeholder: {
            // slightly hacky: avoid showing two spinners if both are showing
            if vm.tags.isLoaded {
                ProgressView()
            }
        }
    }

    @ViewBuilder
    private var title: some View {
        if vm.isTag {
            VStack(alignment: .leading, spacing: 4) {
                ForEach(vm.tagNames, id: \.self) { EdgeLabelText(label: $0, prefix: "#") }
            }
        } else {
            EdgeLabelText(label: vm.transition)
        }
    }

    @ViewBuilder
    var content: some View {
        HStack {
            thumbnail
            ViewThatFits(in: .horizontal) {
                HStack(spacing: 4) {
                    // the line between rows starts at the symbol of a system label, not after it
                    title.alignmentGuide(.listRowSeparatorLeading) { $0[.leading] }
                    Spacer()
                    // it's useful for tags to still be in a flow layout
                    // because their might be a thumbnail that gives more than
                    // 1 line of vertical space
                    FlowLayout(spacing: 4) {
                        badges
                        tags
                    }
                    // if rendering tags/timestamp right aligned we want the
                    // timestamp to come last
                    timestamp
                }
                VStack(alignment: .leading, spacing: 4) {
                    title.alignmentGuide(.listRowSeparatorLeading) { $0[.leading] }
                    FlowLayout(spacing: 4) {
                        // timestamp comes first to be more scannable
                        timestamp
                        badges
                        tags
                    }
                }
            }
            
        }
    }

    /// Removes the link by the ids of its nodes, so never another one that took its place in the list.
    private func removeButton(role: ButtonRole?) -> some View {
        let what = vm.isTag ? "tag" : "link"
        return Button(role: role) {
            Removal(
                what: what, node: vm.direction == .forward ? "this node" : "the open node",
                remove: vm.removeLink
            ).begin(asking: $removal, reportingTo: $writeProblem)
        } label: {
            Label("Remove", systemImage: vm.isTag ? "tag.slash" : "minus.circle")
        }
        .accessibilityLabel(vm.removalDescription)
    }

    @ViewBuilder
    private var removalItems: some View {
        // the row of a tag offers only to remove that one
        if !vm.isTag, let tags = vm.tags.loaded, !tags.isEmpty {
            Menu {
                RemoveTagButtons(tags: tags, remove: vm.removeTag, removal: $removal, problem: $writeProblem)
            } label: {
                Label("Remove tag", systemImage: "tag.slash")
            }
        }
        removeButton(role: .destructive)
    }

    var body: some View {
        // a stack is always one row; with only the button, whose type varies, the list has to
        // make every row of the node, on every change, to know how many there are
        VStack { cellButton }
            .contextMenu {
                nodeMenuItems(
                    nid: vm.destination.nid,
                    copyDataFilePath: vm.hasData
                        ? { copyPath(of: vm.dataFile, reportingTo: $writeProblem) } : nil,
                    transition: vm.transition.text
                )
                if vm.direction == .forward {
                    Button {
                        addingTag = true
                    } label: {
                        Label("Add tag…", systemImage: "tag")
                    }
                }
                if vm.canRemoveLinks { removalItems }
            }
            .swipeActions(edge: .leading) {
                if vm.direction == .forward && vm.isFavorite {
                    Button {
                        toggleFavorite()
                    } label: {
                        Label("Unfavorite", systemImage: "star.slash")
                    }
                    .tint(.yellow)
                }
                if vm.direction == .forward && !vm.isWorse {
                    Button {
                        toggleWorse()
                    } label: {
                        Label("Worsen", systemImage: "xmark.bin.fill")
                    }
                    .tint(.purple)
                }
            }
            .swipeActions(edge: .trailing, allowsFullSwipe: vm.allowsFullTrailingSwipe) {
                if vm.direction == .forward && vm.isWorse {
                    Button {
                        toggleWorse()
                    } label: {
                        Label("Unworsen", systemImage: "xmark.bin.fill")
                    }
                    .tint(.purple)
                }
                if vm.direction == .forward && !vm.isFavorite {
                    Button {
                        toggleFavorite()
                    } label: {
                        Label("Favorite", systemImage: "star")
                    }
                    .tint(.yellow)
                }
                if vm.canRemoveLinks {
                    // with the destructive role, the row would go before the question is answered
                    removeButton(role: nil).tint(.red)
                }
            }
            .addTagAlert(isPresented: $addingTag, problem: $writeProblem, addTag: vm.addTag)
            .removalAlert($removal, problem: $writeProblem)
            .writeProblemAlert($writeProblem)
            .task { await vm.subscribe() }
    }
}

extension View {
    func pillStyled() -> some View {
        self
            .font(.caption2)
            .padding(4)
            .foregroundColor(.secondary)
            .overlay(
                RoundedRectangle(cornerRadius: 4)
                    .stroke(Color.secondary, lineWidth: 1)
            )
    }
}

#if DEBUG
#Preview {
    NavigationStack {
        List {
            TransitionCell(
                MockTransitionVM(
                    transition: "Million Live",
                    section: .favorites,
                    thumbnail: .loaded(.thumbnail(.loaded(.millionLive11))),
                    tags: .loaded(["millions", "of", "tags", "that", "cause", "horizontal", "space", "to", "overflow"])
                ).eraseToAnyTransitionVM()
            )
            TransitionCell(
                MockTransitionVM(
                    transition: "More More Jump",
                    thumbnail: .loaded(.thumbnail(.loaded(.moreMoreJumpBackground))),
                    timestamp: .loaded(Date(timeIntervalSince1970: 0))
                ).eraseToAnyTransitionVM()
            )
            TransitionCell(
                MockTransitionVM(
                    transition: "worse",
                    section: .worse
                ).eraseToAnyTransitionVM()
            )
            TransitionCell(
                MockTransitionVM(
                    transition: "backlink",
                    // backlinks shouldn't have favorite/etc. swipe actions
                    section: .backlink,
                    tags: .loaded(["millions", "of", "tags", "that", "cause", "horizontal", "space", "to", "overflow"])
                ).eraseToAnyTransitionVM()
            )
            TransitionCell(
                MockTransitionVM(
                    transition: "Hello world!",
                    timestamp: .loaded(Date(timeIntervalSince1970: 0)),
                    tags: .loaded(["hello", "world"])
                ).eraseToAnyTransitionVM()
            )
            TransitionCell(
                MockTransitionVM(
                    transition: "Only loading tags",
                    timestamp: .loaded(Date(timeIntervalSince1970: 0)),
                    tags: .loading
                ).eraseToAnyTransitionVM()
            )
            TransitionCell(
                MockTransitionVM(
                    transition: "Loading tags and timestamp",
                    timestamp: .loading,
                    tags: .loading
                ).eraseToAnyTransitionVM()
            )
            TransitionCell(
                MockTransitionVM(
                    transition: "Only loading timestamp",
                    timestamp: .loading,
                    tags: .loaded(["hello", "world"])
                ).eraseToAnyTransitionVM()
            )
        }
    }
}
#endif
