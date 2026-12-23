/// Values of `meta.maintenance`: while one is set, clients refuse to write.
public enum Maintenance: String, Sendable, Equatable {
    /// The engine rebuilds the materialized tables from the remote.
    case rebuilding
    /// A binary migrates the schema.
    case migrating
    /// The database takes a new device id (a copy, or joining a re-seeded
    /// remote).
    case newIdentity = "new-identity"
}
