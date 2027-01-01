//
//  NodeScreen.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/15/22.
//

import GraphLogStore
import SwiftUI
import UniformTypeIdentifiers

extension DeletedEdges {
    /// What the user must know before deleting the node. Its screen shows only the links from and to
    /// it, so of a label it would look as if few links went.
    var warning: String {
        func links(_ count: Int) -> String { "\(count.formatted()) \(count == 1 ? "link" : "links")" }
        var sentences = [
            "This deletes the node and its data on every device that has this graph, with the "
                + "\(links(ofNode)) from and to it."
        ]
        if labelled > 0 {
            sentences.append(
                "The node is also the label of \(links(labelled)) between other nodes, which will be "
                    + "deleted too.")
        }
        sentences.append(
            "Nodes that only this one leads to are kept, but you can find them only with gc in ge. "
                + "This can't be undone.")
        return sentences.joined(separator: " ")
    }
}

@MainActor
struct NodeScreen: View {
    @State var vm: AnyNodeVM

    init(of node: AnyNodeVM) {
        _vm = State(wrappedValue: node)
    }

    @State var showingLinks: Bool = false
    /// What deleting the node would delete too, while the user is asked.
    @State var deletion: DeletedEdges?
    @State var addingTag = false
    @State private var search = RowSearch()
    @State private var isSearching = false
    /// Of data that isn't shown, if the graph says anything of it.
    @State var dataDescription: DataDescription?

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
        let isFiltering = !search.filter.isEmpty
        let result = isFiltering ? search.result : nil
        List {
            if !isFiltering {
                if let conflict = state.conflict {
                    ConflictSection("Conflicting versions", vm: vm, conflict: conflict)
                } else {
                    dataStatus(state.data)
                }
                ForEach(state.nameConflicts, id: \.node) { conflict in
                    ConflictSection("Conflicting names", vm: vm, conflict: conflict)
                }
            }

            ForEach(result?.sections ?? state.sections) { section in
                Section {
                    ForEach(section.rows) { TransitionCell($0) }
                } header: {
                    if let title = section.title { Text(title) }
                }
            }

            switch result?.tagReading {
            case .slow: Text("Still looking through the tags…").foregroundStyle(.secondary)
            case .incomplete: Text("Some tags can't be read, so links may be missing here.").foregroundStyle(.secondary)
            case .begun, .done, nil: EmptyView()
            }
        }
        .overlay {
            if let result, result.sections.isEmpty, result.tagReading == .done {
                ContentUnavailableView.search(text: search.typed)
            }
        }
        .searchable(text: $search.typed, isPresented: $isSearching, prompt: "Filter links and tags")
        .textInputAutocapitalization(.never)
        .autocorrectionDisabled()
        .background {
            Button("Filter links and tags") { isSearching = true }
                .keyboardShortcut("f")
                .hidden()
        }
        // the node's data can arrive meanwhile, and would take the place of the list
        .onChange(of: isSearching || isFiltering) { if $1 { showingLinks = true } }
        .task { await search.followRows(of: vm) }
        .task(id: search.tagReadings) { await search.readTags(of: vm) }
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
                .preventSleepingWhileReceiving(state.data.isAwaited)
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
                        ? nil : { copyPath(of: vm.dataFile) },
                    dataFileIsCopy: vm.isEditable,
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
                    perform({ deletion = try await vm.edgesDeleted() }, as: "Can't delete the node")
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
        if state.isDeleted {
            // without the menus: adding a tag would make the node again, without its data
            ContentUnavailableView("This node was deleted", systemImage: "trash")
        } else {
            loadedContent(state)
                .toolbar { toolbarContent(for: state) }
                .alert(
                    "Really force delete node?",
                    isPresented: Binding(get: { deletion != nil }, set: { if !$0 { deletion = nil } }),
                    presenting: deletion,
                    actions: { _ in
                        Button("Delete", role: .destructive) {
                            perform(vm.forceRemove, as: "Can't delete the node")
                        }
                    },
                    message: { Text($0.warning) }
                )
                .addTagAlert(isPresented: $addingTag, addTag: vm.addTag)
        }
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
