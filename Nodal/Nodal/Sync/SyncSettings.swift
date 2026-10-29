//
//  SyncSettings.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/21/26.
//

import Foundation
import GraphSync
import SyncService

/// Where one of the app's own graphs syncs (iOS, where the app runs the sync engine): the fields of
/// a graph in `graph-syncd`'s configuration (docs/storage-sync.md, Sync configuration). Kept in the
/// user defaults under the graph directory's name, since the app's container moves between installs.
struct SyncSettings: Codable, Equatable, Sendable {
    /// An `https:` URL of an S3-compatible service (for R2, `https://<account>.r2.cloudflarestorage.com`),
    /// or a `file:` URL of a directory holding buckets.
    var endpoint = ""
    var bucket = ""
    /// `auto` for R2.
    var region = "auto"
    var prefix = ""

    var isComplete: Bool {
        !endpoint.trimmingCharacters(in: .whitespaces).isEmpty
            && !bucket.trimmingCharacters(in: .whitespaces).isEmpty
    }

    private static func key(forGraph directory: URL) -> String {
        "syncSettings.\(directory.lastPathComponent)"
    }

    static func load(forGraph directory: URL, defaults: UserDefaults = .standard) -> SyncSettings? {
        guard let data = defaults.data(forKey: key(forGraph: directory)) else { return nil }
        do {
            return try JSONDecoder().decode(SyncSettings.self, from: data)
        } catch {
            logError("unreadable sync settings for \(directory.lastPathComponent): \(error)")
            return nil
        }
    }

    func save(forGraph directory: URL, defaults: UserDefaults = .standard) throws {
        defaults.set(try JSONEncoder().encode(self), forKey: Self.key(forGraph: directory))
    }

    struct MissingCredentials: Error, CustomStringConvertible {
        var description: String { "no object storage credentials are saved; enter them in the sync settings" }
    }

    /// The object store these settings name, with credentials from `credentials` when the endpoint
    /// needs them.
    func objectStore(forGraph directory: URL, credentials: any CredentialStore) throws -> any ObjectStore {
        try configuration(forGraph: directory).objectStore {
            guard let stored = try credentials.load() else { throw MissingCredentials() }
            return stored
        }
    }

    var trimmedPrefix: String { prefix.trimmingCharacters(in: .whitespaces) }
}

extension SyncSettings {
    /// The fields of a configuration entry (a graph synced by `graph-syncd` on a Mac).
    init(_ graph: GraphConfiguration) {
        self.init(endpoint: graph.endpoint, bucket: graph.bucket, region: graph.region, prefix: graph.prefix)
    }

    /// These settings as a configuration entry of the graph in `directory`.
    func configuration(forGraph directory: URL) -> GraphConfiguration {
        let region = region.trimmingCharacters(in: .whitespaces)
        var path = directory.standardizedFileURL.path(percentEncoded: false)
        while path.count > 1 && path.hasSuffix("/") { path.removeLast() }
        return GraphConfiguration(
            directory: path,
            endpoint: endpoint.trimmingCharacters(in: .whitespaces),
            bucket: bucket.trimmingCharacters(in: .whitespaces),
            region: region.isEmpty ? "auto" : region,
            prefix: trimmedPrefix
        )
    }

    var remoteOptions: RemoteOptions {
        configuration(forGraph: URL(filePath: "/")).remoteOptions
    }
}
