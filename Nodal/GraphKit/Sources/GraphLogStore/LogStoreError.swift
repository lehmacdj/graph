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
    /// The stored bytes of an operation are incomplete.
    case damagedOperation(device: DeviceID, seq: UInt64)
    /// Only a recovery applies operations of the database's own device id.
    case ownOperationReceived(seq: UInt64)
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
        case .damagedOperation(let device, let seq):
            "The database is damaged: change \(seq) of device \(device.hex) is incomplete "
                + "(damaged-operation)"
        case .ownOperationReceived(let seq):
            "Change \(seq) came from the remote under this database's own device id "
                + "(own-operation-received)"
        case .blobTooLarge(let bytes):
            "The data is \(bytes) bytes, and a graph can hold at most "
                + "\(ContentStore.maximumSize) in one node (blob-too-large)"
        case .blobMissing(let hash):
            "The data \(hash.hex) isn't on this device (blob-missing)"
        case .blobDamaged(let hash):
            "The file of the data \(hash.hex) is damaged (blob-damaged)"
        }
    }

    public var errorDescription: String? { description }
}
