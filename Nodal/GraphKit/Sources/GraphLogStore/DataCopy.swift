import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import ImageIO
import UniformTypeIdentifiers

/// Copies of data for other programs. They never get the graph's own file, since one that saves
/// over it destroys the data. Nor can they write the copy, since that would change nothing in the graph.
extension LogStore {
    /// Copies the node's data to a file in the directory, which is made if it isn't there. The
    /// file is named by the node, with the extension of its type. Data that isn't here throws
    /// `blobMissing`, and data that is damaged in the database `inlineDataDamaged`.
    /// - Returns: nil if the node has no data, or data in conflict.
    public nonisolated func copyData(of node: NodeID, to directory: URL) async throws -> URL? {
        guard case .content(let hash, _, let stored) = try await data(of: node) else { return nil }
        let inline = try stored.map(hash.checked)
        if inline == nil, try !blobs.isIntact(hash) { throw LogStoreError.blobMissing(hash) }
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        let content = try inline ?? Data(contentsOf: blobs.url(for: hash), options: .alwaysMapped)
        let name = try await fileExtension(of: node, imageType: Self.imageType(of: content))
            ?? Self.fileExtension(ofText: content) ?? "data"
        let copy = directory.appending(path: "\(node.text).\(name)")
        if let inline {
            try inline.write(to: copy, options: .withoutOverwriting)
        } else if copyfile(
            blobs.url(for: hash).path, copy.path, nil, copyfile_flags_t(COPYFILE_CLONE)) != 0
        {
            throw GraphStoreError.fileSystem(path: copy.path, errno: errno)
        }
        // The bucket doesn't have what becomes of the copy.
        try? blobs.setBackupMark?(copy, false)
        try FileManager.default.setAttributes([.posixPermissions: 0o444], ofItemAtPath: copy.path)
        return copy
    }

    /// The extension of the type that the content shows, or else of the stated one.
    private func fileExtension(of node: NodeID, imageType: UTType?) throws -> String? {
        let shown = imageType?.preferredMIMEType.flatMap { MediaType($0) }
        let stated = try read { try labelReader.typesWithExtensions(of: node) }
        func usual(_ type: (names: [MediaType], extensions: [String])) -> String? {
            type.names.flatMap { FileType.byMediaType[$0]?.extensions ?? [] }
                .first(where: type.extensions.contains) ?? type.extensions.first
        }
        guard let imageType else { return stated.lazy.compactMap(usual).first }
        return stated.filter { type in shown.map(type.names.contains) ?? false }
            .lazy.compactMap(usual).first
            ?? shown.flatMap { FileType.byMediaType[$0]?.extensions.first }
            ?? imageType.preferredFilenameExtension
    }

    private static func imageType(of content: Data) -> UTType? {
        CGImageSourceCreateWithData(content as CFData, nil).flatMap(CGImageSourceGetType)
            .flatMap { UTType($0 as String) }
    }

    /// Goes by the first 64 KiB, since a text can have any size.
    private static func fileExtension(ofText content: Data) -> String? {
        let start = content.prefix(65_536)
        let isCut = start.count < content.count
        // The cut can go through a character of up to four bytes, and through a URL.
        guard var text = (0...(isCut ? 3 : 0)).lazy
            .compactMap({ String(data: start.dropLast($0), encoding: .utf8) }).first
        else { return nil }
        if isCut, let end = text.unicodeScalars.lastIndex(of: "\n") { text = String(text[..<end]) }
        return MediaType(ofText: text)
            .flatMap { FileType.byMediaType[$0]?.extensions.first }
    }
}

extension LabelReader {
    /// The types that the node is a member of, by their first MIME type, each with those of its
    /// extensions that can be in the name of a file.
    fileprivate func typesWithExtensions(
        of node: NodeID
    ) throws -> [(names: [MediaType], extensions: [String])] {
        func text(_ label: NodeID) throws -> String? {
            let label = try self.label(label)
            return label.isPlain ? label.shownText : nil
        }
        let types = try tables.edges(.sink, node).filter { $0.label == SystemNodes.member }
            .map(\.source)
        func type(_ type: NodeID) throws -> (names: [MediaType], extensions: [String]) {
            let names = try tables.edges(.sink, type)
            let extensions = try names.filter { $0.source == SystemNodes.fileExtensions }
                .compactMap { try text($0.label) }
                .filter { $0.wholeMatch(of: /[A-Za-z0-9]{1,20}/) != nil }
            var mimeTypes: Set<MediaType> = []
            for name in names {
                for top in try tables.edges(.sink, name.source)
                where top.source == SystemNodes.mimeTypes {
                    guard let type = try text(top.label), let subtype = try text(name.label)
                    else { continue }
                    mimeTypes.insert(MediaType(type, subtype))
                }
            }
            return (mimeTypes.sorted { $0.description < $1.description }, Set(extensions).sorted())
        }
        return try Set(types).map(type).sorted {
            ($0.names.first?.description ?? "~") < ($1.names.first?.description ?? "~")
        }
    }
}
