//
//  LinkForTransition.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/19/22.
//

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
        if isRemote {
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
    var content: some View {
        HStack {
            thumbnail
            ViewThatFits {
                HStack(spacing: 4) {
                    EdgeLabelText(label: vm.transition)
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
                    EdgeLabelText(label: vm.transition)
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

    var body: some View {
        cellButton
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
            .swipeActions(edge: .trailing) {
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
            }
            .addTagAlert(isPresented: $addingTag, problem: $writeProblem, addTag: vm.addTag)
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
