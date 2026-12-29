/// Values of `meta.maintenance`: while one is set, clients refuse to write.
public enum Maintenance: String, Sendable, Equatable {
    /// A new device reads the history from the bucket.
    case joining
    /// The tables are made again from the log.
    case rebuilding
    /// A program migrates the schema.
    case migrating
    /// The graph is being deleted from this device. Nobody can open it any more. The format has
    /// this state, but no program sets it yet.
    case removing
}
