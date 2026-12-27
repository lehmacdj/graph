//
//  NodeScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/15/22.
//

import SwiftUI
import UniformTypeIdentifiers

@MainActor
struct NodeScreen: View {
    @State var vm: AnyNodeVM

    init(of node: AnyNodeVM) {
        _vm = State(wrappedValue: node)
    }

    @State var showingLinks: Bool = false
    @State var showingForceDeleteNodeConfirmation: Bool = false
    @State var addingTag = false
    /// Of data that isn't shown, if the graph says anything of it.
    @State var dataDescription: DataDescription?
    /// A write that the graph refused or that failed, shown until dismissed.
    @State var writeProblem: WriteProblem?
    @State private var removal: Removal?

    /// Where getting the node's data stands, while it can't be shown.
    @ViewBuilder
    func dataStatus(_ data: NeededData) -> some View {
        switch data {
        case .pending:
            Section {
                Label {
                    Text("Downloading the data…")
                    if let dataDescription { Text(dataDescription.text) }
                } icon: {
                    ProgressView()
                }
            }
        case .offered(let url, let size):
            Section("Data") {
                if let dataDescription {
                    Text(dataDescription.text)
                        .font(.callout)
                        .foregroundStyle(.secondary)
                }
                Button("Download \(DataDescription.text(ofSize: size))", systemImage: "icloud.and.arrow.down") {
                    Task { await vm.retryData(at: url) }
                }
            }
        case .unavailable(let url, let problem):
            Section("Data") {
                Text(problem.description)
                    .font(.callout)
                    .foregroundStyle(problem.kind == .broken ? AnyShapeStyle(.red) : AnyShapeStyle(.secondary))
                    .textSelection(.enabled)
                if let dataDescription {
                    Text(dataDescription.text)
                        .font(.callout)
                        .foregroundStyle(.secondary)
                }
                if problem.kind != .notSyncing {
                    Button("Try again") {
                        Task { await vm.retryData(at: url) }
                    }
                }
            }
        case .noData, .loaded:
            EmptyView()
        }
    }

    @ViewBuilder
    func links(_ state: NodeState) -> some View {
        List {
            if let conflict = state.conflict {
                ConflictSection("Conflicting versions", vm: vm, conflict: conflict, problem: $writeProblem)
            } else {
                dataStatus(state.data)
            }
            ForEach(state.nameConflicts, id: \.node) { conflict in
                ConflictSection("Conflicting names", vm: vm, conflict: conflict, problem: $writeProblem)
            }

            if !state.tags.isEmpty {
                Section("Tags") {
                    FlowLayout(spacing: 4) {
                        ForEach(state.tags, id: \.self) { tag in
                            EdgeLabelText(label: tag, prefix: "#")
                                .pillStyled()
                        }
                    }
                    // a row of a list has only one menu
                    .contextMenu {
                        if vm.canRemoveLinks {
                            Section("Remove tag") {
                                RemoveTagButtons(
                                    tags: state.tags, remove: vm.removeTag, removal: $removal,
                                    problem: $writeProblem)
                            }
                        }
                    }
                }
            }

            if let favorites = state.favoriteLinks,
               favorites.count > 0
            {
                Section("Favorites") {
                    ForEach(favorites) { favorite in
                        TransitionCell(favorite)
                    }
                }
            }

            Section {
                ForEach(state.links) { link in
                    TransitionCell(link)
                }
            }

            Section("Backlinks") {
                ForEach(state.backlinks) { backlink in
                    TransitionCell(backlink)
                }
            }

            if let worses = state.worseLinks,
               worses.count > 0
            {
                Section("Worse") {
                    ForEach(worses) { worse in
                        TransitionCell(worse)
                    }
                }
            }
        }
    }

    @State var navigationVisible = true

    @ViewBuilder
    func loadedContent(_ state: NodeState) -> some View {
        if let data = state.data.loaded?.data, !showingLinks {
            ShownDataView(data: data, detail: .full) { shown in
                switch shown {
                case .image(let uiImage, let size):
                    ImageView(uiImage: uiImage, size: size, extraContentVisible: navigationVisible)
                        .onTapGesture { navigationVisible = !navigationVisible }
                        .navigationBarHidden(!navigationVisible)
                        .statusBar(hidden: !navigationVisible)
                case .text(let text, let wholeSize):
                    if wholeSize == nil,
                       let url = URL(string: text.trimmingCharacters(in: .whitespacesAndNewlines)),
                       url.scheme?.starts(with: "http") ?? false {
                        SafariView(url: url)
                    } else {
                        TextScreen(text: text, wholeSize: wholeSize)
                    }
                case .unknown(let size):
                    // TODO: add support for more data types
                    ContentUnavailableView(
                        "This data can't be shown here",
                        systemImage: "doc",
                        description: Text((dataDescription ?? DataDescription(type: nil, size: size)).text)
                    )
                }
            }
        } else {
            links(state)
                .refreshable { await vm.reload() }
        }
    }

    @ToolbarContentBuilder
    func toolbarContent(for state: NodeState) -> some ToolbarContent {
        if state.isReappearedStub {
            // as on the node's rows, and here also while its data covers the screen
            ToolbarItem(placement: .navigationBarTrailing) {
                Menu {
                    Text("This node was merged into another one, and has new changes since then. "
                        + "`ge mg` with both nodes moves them there too.")
                } label: {
                    Image(systemName: "arrow.triangle.merge")
                        .foregroundStyle(.orange)
                        .accessibilityLabel("merged, has new changes")
                }
            }
        }
        ToolbarItem(placement: .navigationBarTrailing) {
            Menu {
                nodeMenuItems(
                    nid: vm.nid,
                    copyDataFilePath: state.data == .noData
                        ? nil : { copyPath(of: vm.dataFile, reportingTo: $writeProblem) },
                    transition: nil
                )
            } label: {
                Image(systemName: "link")
            } primaryAction: {
                UIPasteboard.general.string = String(describing: vm.nid)
            }
        }
        ToolbarItem(placement: .navigationBarTrailing) {
            Menu {
                Button {
                    addingTag = true
                } label: {
                    Label("Add tag…", systemImage: "tag")
                }
                Button("Force delete node", role: .destructive) {
                    showingForceDeleteNodeConfirmation = true
                }
                // TODO: "smart" actions that lists some common actions on nodes that can be done quickly
                // e.g. apply specific tags
            } label: {
                Image(systemName: "ellipsis")
            }
        }
        ToolbarItem(placement: .navigationBarTrailing) {
            Button {
                vm.sortOrder = vm.sortOrder.next
            } label: {
                SortOrderIcon(sortOrder: vm.sortOrder)
            }
            .contextMenu {
                ForEach(Array(NodeSortOrder.allCases.enumerated()), id: \.offset) { _, order in
                    Button {
                        vm.sortOrder = order
                    } label: {
                        Label {
                            Text(order.name)
                        } icon: {
                            SortOrderIcon(sortOrder: order)
                        }
                    }
                }
            }
        }
        if state.data.loaded != nil {
            ToolbarItem(placement: .navigationBarTrailing) {
                Button(action: { showingLinks.toggle() }) {
                    if showingLinks {
                        Image(systemName: "eye.fill")
                    } else {
                        Image(systemName: "list.bullet")
                    }
                }
            }
        }
    }

    @ViewBuilder
    func content(for state: NodeState) -> some View {
        loadedContent(state)
            .toolbar { toolbarContent(for: state) }
            .alert(
                "Really force delete node?",
                isPresented: $showingForceDeleteNodeConfirmation,
                actions: {
                    Button("Delete", role: .destructive) {
                        // TODO: make state a state machine that transitions to a deleted state
                        perform(vm.forceRemove, reportingTo: $writeProblem, as: "Can't delete the node")
                    }
                },
                message: {
                    Text("Force deleting a node is not reversible.")
                }
            )
            .addTagAlert(isPresented: $addingTag, problem: $writeProblem, addTag: vm.addTag)
            .removalAlert($removal, problem: $writeProblem)
            .writeProblemAlert($writeProblem)
    }

    var body: some View {
        Suspense(vm.state) { state in
            content(for: state)
                .task(id: state.data) { dataDescription = await vm.dataDescription() }
        }
        .task { await vm.subscribe() }
    }
}

#if DEBUG
#Preview {
    NavigationStack {
        NodeScreen(
            of: MockNodeVM(
                nid: NID(fake: 91),
                data: nil,
                favoriteLinks: [
                    .init(transition: "some favorite")
                ],
                links: [
                    .init(thumbnail: .loaded(.thumbnail(.loaded(.millionLive11)))),
                    .init(thumbnail: .loaded(.thumbnail(.loaded(.moreMoreJumpBackground)))),
                    .init(transition: "some named link"),
                    .init(transition: "some other link"),
                ],
                tags: ["foo", "bar", "baz", "white", "red", "green", "blue", "purple"]
            )
            .eraseToAnyNodeVM()
        )
    }
}
#endif
