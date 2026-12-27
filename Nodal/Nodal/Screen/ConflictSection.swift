//
//  ConflictSection.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/23/26.
//

import SwiftUI

/// The versions of data in conflict, in place of the data
/// (docs/storage-sync-next/data-conflicts-in-use.md, The app).
struct ConflictSection: View {
    let title: String
    let vm: AnyNodeVM
    let conflict: DataConflict
    @Binding var problem: WriteProblem?

    init(_ title: String, vm: AnyNodeVM, conflict: DataConflict, problem: Binding<WriteProblem?>) {
        self.title = title
        self.vm = vm
        self.conflict = conflict
        _problem = problem
    }

    private var withData: Int { conflict.versions.count { !$0.isDeletion } }

    var body: some View {
        Section(title) {
            ForEach(conflict.versions) { version in
                VersionRow(
                    vm: vm,
                    version: version,
                    time: conflict.time(of: version, now: Date()),
                    keep: {
                        perform({ try await vm.keep(version, in: conflict) }, reportingTo: $problem, as: "Can't keep the version")
                    }
                )
            }
            if conflict.canKeepAll {
                Button(withData == 2 ? "Keep both" : "Keep all") {
                    perform({ try await vm.keepAll(in: conflict) }, reportingTo: $problem, as: "Can't keep the versions")
                }
            }
        }
    }
}

private struct VersionRow: View {
    let vm: AnyNodeVM
    let version: DataConflict.Version
    let time: String
    let keep: () -> Void

    @State private var data: Loading<Data> = .loading
    @State private var showingAll = false
    /// How often the user has asked for data that isn't on this device.
    @State private var attempt = 0

    var body: some View {
        VStack(alignment: .leading, spacing: 8) {
            if version.isDeletion {
                Text("Deleted on \(version.device), \(time)")
            } else {
                Button {
                    if data.loaded == nil { attempt += 1 }
                    showingAll = true
                } label: {
                    VStack(alignment: .leading, spacing: 4) {
                        VersionContent(data: data, isPreview: true)
                        Text("\(version.device), \(time), \(version.size)")
                            .font(.caption)
                            .foregroundStyle(.secondary)
                    }
                    .contentShape(Rectangle())
                }
                .buttonStyle(.plain)
            }
            // without a style of its own a button takes over the entire row
            if case .failed(let error) = data, (error as? DataProblem)?.kind != .notSyncing {
                Button("Try again") { attempt += 1 }
                    .buttonStyle(.borderless)
            }
            if version.isDeletion {
                Button("Delete the data", role: .destructive, action: keep)
                    .buttonStyle(.borderless)
            } else {
                Button("Keep this version", action: keep)
                    .buttonStyle(.borderless)
            }
        }
        .task(id: [AnyHashable(version), AnyHashable(attempt)]) {
            if version.isDeletion { return }
            data = .loading
            for await update in await vm.dataUpdates(of: version, downloading: attempt > 0) {
                data = update
            }
        }
        .sheet(isPresented: $showingAll) {
            NavigationStack {
                ScrollView {
                    VersionContent(data: data, isPreview: false)
                        .frame(maxWidth: .infinity, alignment: .leading)
                        .padding()
                }
                .navigationTitle("\(version.device), \(time)")
                .navigationBarTitleDisplayMode(.inline)
                .toolbar {
                    Button("Done") { showingAll = false }
                }
            }
        }
    }
}

/// An image, a text, or the first lines or a thumbnail of one.
private struct VersionContent: View {
    let data: Loading<Data>
    let isPreview: Bool

    private func isBroken(_ error: any Error) -> Bool {
        (error as? DataProblem).map { $0.kind == .broken } ?? true
    }

    var body: some View {
        switch data {
        case .idle:
            Label("Not on this device. Tap to download.", systemImage: "icloud.and.arrow.down")
                .font(.callout)
                .foregroundStyle(.secondary)
        case .loading:
            ProgressView()
        case .failed(let error):
            Text(describe(error))
                .font(.callout)
                .foregroundStyle(isBroken(error) ? AnyShapeStyle(.red) : AnyShapeStyle(.secondary))
        case .loaded(let data):
            if let image = UIImage(data: data) {
                Image(uiImage: image)
                    .resizable()
                    .aspectRatio(contentMode: .fit)
                    .frame(maxHeight: isPreview ? 120 : nil)
            } else if let text = data.text {
                if isPreview {
                    // a long text takes a while to lay out, also when most of it isn't shown
                    Text(text.prefix(500)).lineLimit(3)
                } else {
                    Text(text).textSelection(.enabled)
                }
            } else {
                Text("Data of an unknown kind")
                    .foregroundStyle(.secondary)
            }
        }
    }
}

extension DataConflict.Version {
    var size: String {
        guard case .content(_, let size, _) = content else { return "no data" }
        return Int64(size).formatted(.byteCount(style: .file))
    }
}

extension DataConflict {
    /// When the version was written, in local time: with seconds if another was written in the same
    /// minute, and with the year if it isn't this one.
    func time(of version: Version, now: Date, calendar: Calendar = .current) -> String {
        let isAmbiguous = versions.count {
            calendar.isDate($0.written, equalTo: version.written, toGranularity: .minute)
        } > 1
        let isThisYear = calendar.isDate(version.written, equalTo: now, toGranularity: .year)
        let formatter = DateFormatter()
        formatter.calendar = calendar
        formatter.timeZone = calendar.timeZone
        formatter.setLocalizedDateFormatFromTemplate(
            "MMMd\(isThisYear ? "" : "y")Hmm\(isAmbiguous ? "ss" : "")")
        return formatter.string(from: version.written)
    }
}
