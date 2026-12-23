import Foundation
import GraphEncryption
import GraphStore

/// What only the new design's store reports. Errors that it shares with the
/// prototype's are `GraphStoreError`s.
public enum LogStoreError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// The database is one of the prototype's.
    case prototypeDatabase
    /// The store was opened only to read.
    case readOnly
    /// A copy of a synced database must take a new device id, but it has
    /// changes that were never announced, and moving those isn't built.
    case copyWithPendingChanges(count: Int64)
    /// A change that this program encoded isn't valid: a bug in it.
    case wroteInvalidChange(reason: String)
    /// The versions that a change is to replace were read before a rebuild or a
    /// new device id, after which their tags may name other writes.
    case versionsRenamed
    /// The stored bytes of an operation are incomplete.
    case damagedOperation(device: DeviceID, seq: UInt64)
    /// Only a recovery applies operations of the database's own device id.
    case ownOperationReceived(seq: UInt64)
    /// Only a graph that isn't synced is rebuilt from its log by itself.
    case rebuildNeedsLocalGraph
    /// The log lacks an operation that the tables were made from.
    case incompleteLog(device: DeviceID, seq: UInt64)
    /// A newer program wrote an operation that a rebuild has to apply.
    case rebuildNeedsUpgrade(device: DeviceID, seq: UInt64)
    case tooLittleSpace(change: Int64, needed: Int64, available: Int64)
    case blobTooLarge(bytes: UInt64)
    /// No file holds the blob.
    case blobMissing(ContentHash)
    /// The file of a blob doesn't hold what its name says.
    case blobDamaged(ContentHash)

    public var description: String {
        switch self {
        case .prototypeDatabase:
            "This graph was made by the prototype of synced graphs, whose format the "
                + "program no longer uses (prototype-database)"
        case .readOnly:
            "The graph was opened only to read (read-only)"
        case .copyWithPendingChanges(let count):
            "This graph is a copy of a synced graph and must take a new device id before it "
                + "is written to, but it has \(count) changes that were never uploaded, and "
                + "this version can't move them to a new id (copy-with-pending-changes)"
        case .wroteInvalidChange(let reason):
            "The program encoded this change wrongly, so it wasn't saved: \(reason). "
                + "This is a bug (wrote-invalid-change)"
        case .versionsRenamed:
            "The graph was rebuilt after you opened this data, so the program can't tell any more "
                + "which versions your change replaces. Nothing was changed; look at the data "
                + "again, and then repeat the change (versions-renamed)"
        case .damagedOperation(let device, let seq):
            "The database is damaged: change \(seq) of device \(device.hex) is incomplete "
                + "(damaged-operation)"
        case .ownOperationReceived(let seq):
            "Change \(seq) came from the remote under this database's own device id "
                + "(own-operation-received)"
        case .rebuildNeedsLocalGraph:
            "This graph is synced, and only a graph that isn't can be rebuilt here "
                + "(rebuild-needs-local-graph)"
        case .incompleteLog(let device, let seq):
            "The graph can't be rebuilt from its log, which lacks change \(seq) of device "
                + "\(device.hex) (incomplete-log)"
        case .rebuildNeedsUpgrade(let device, let seq):
            "The graph can't be rebuilt by this version: a newer one wrote change \(seq) of "
                + "device \(device.hex). Update the program (upgrade-needed)"
        case .tooLittleSpace(let change, let needed, let available):
            "Applying a change of \(Self.size(change)) needs about \(Self.size(needed)) of free "
                + "space, and the disk has \(Self.size(available)) (too-little-space)"
        case .blobTooLarge(let bytes):
            "The data is \(bytes) bytes, and a graph can hold at most "
                + "\(ContentStore.maximumSize) in one node (blob-too-large)"
        case .blobMissing(let hash):
            "The data \(hash.hex) isn't on this device (blob-missing)"
        case .blobDamaged(let hash):
            "The file of the data \(hash.hex) is damaged (blob-damaged)"
        }
    }

    private static func size(_ bytes: Int64) -> String {
        bytes.formatted(.byteCount(style: .file))
    }

    public var errorDescription: String? { description }
}
