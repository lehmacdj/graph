import Foundation

/// A type of files that the programs know. It counts as long as the type has no
/// node in the graph (docs/storage-sync-next/imports-types-and-migration.md,
/// Where the types come from).
struct FileType: Decodable, Sendable {
    let mime: MediaType
    /// The usual one first.
    let extensions: [String]
    /// The more general types that it is directly a kind of.
    let kindOf: [MediaType]

    private enum CodingKeys: CodingKey {
        case mime, extensions, kindOf
    }

    init(from decoder: any Decoder) throws {
        let values = try decoder.container(keyedBy: CodingKeys.self)
        func mediaType(_ text: String) throws -> MediaType {
            guard let type = MediaType(text) else {
                throw DecodingError.dataCorruptedError(
                    forKey: .mime, in: values, debugDescription: "\(text) is no MIME type")
            }
            return type
        }
        mime = try mediaType(values.decode(String.self, forKey: .mime))
        extensions = try values.decodeIfPresent([String].self, forKey: .extensions) ?? []
        kindOf = try (values.decodeIfPresent([String].self, forKey: .kindOf) ?? []).map(mediaType)
    }

    /// The table of types, from `shared/file-types.json`, in the order in which
    /// types with the same extension are preferred.
    static let all: [FileType] = {
        struct File: Decodable {
            let types: [FileType]
        }
        // The file is part of the program, so it is what the tests found it to be.
        return try! JSONDecoder().decode(
            File.self, from: Data(PackageResources.file_types_json)).types
    }()

    static let byMediaType = Dictionary(uniqueKeysWithValues: all.map { ($0.mime, $0) })
}
