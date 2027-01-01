import Foundation
import GraphEncryption
import GraphStore

/// What only the new design's store reports. Errors that it shares with the
/// prototype's are `GraphStoreError`s.
public enum LogStoreError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// The database is one of the prototype's.
    case prototypeDatabase
    /// There is no time after that of the last change.
    case clockAtItsEnd
    /// The store was opened only to read.
    case readOnly
    /// A change that this program encoded isn't valid: a bug in it.
    case wroteInvalidChange(reason: String)
    /// An action of this program lists a tag that it must not: a bug in it.
    case wroteWrongTag(reason: String)
    /// The stored bytes of a change are incomplete, or don't give its id.
    case damagedChange(String)
    /// The bytes of a change weren't the same when they were read again.
    case changedWhileRead(ChangeID)
    /// Something in the database besides the changes is damaged. The code is the one that
    /// `ge`'s fsck gives it.
    case damagedDatabase(String, code: String)
    /// What the index of the changes that aren't sent lacks may never be sent.
    case unsentMarksNotMended(reason: String)
    /// Another program made this index or trigger in a table of the graph.
    case foreignDefinition(String)
    /// Why a graph wasn't rebuilt, and what helps.
    case rebuildRefused(because: String, RebuildRefusal)
    /// The log has lost changes that the bucket has, and no engine reads that now.
    case lostChangesUnreachable(because: String)
    /// A newer program wrote a change that a rebuild has to apply.
    case rebuildNeedsUpgrade(ChangeID)
    case notEnoughSpace(change: Int64, needed: Int64, available: Int64)
    /// This device's log in the bucket has no position left.
    case positionsUsedUp
    case blobTooLarge(bytes: UInt64)
    /// Another graph is at the path of this one now, or none.
    case graphMoved(URL)
    /// No file holds the blob.
    case blobMissing(ContentHash)
    /// The file of a blob doesn't hold what its name says.
    case blobDamaged(ContentHash)
    /// The bytes that the tables have for the data aren't what its hash says.
    case inlineDataDamaged(ContentHash)
    /// The graph is only on this device.
    case notSynced
    /// This device was retired from the graph.
    case retiredDevice
    /// Another device was to be retired, and this one was named.
    case ownDevice
    /// No device of the graph has this id or name.
    case deviceNotFound(String)
    /// Several devices have this id or name. The lines name them.
    case severalDevices(String, [String])
    /// The bucket has no status of the device with this label, which could say that it
    /// is retired.
    case deviceHasNoStatus(String)
    /// This device isn't retired, since it holds this many changes that the bucket is known to
    /// lack.
    case bucketLacksChanges(Int, URL)
    /// This device isn't retired, since its log has lost changes, and nothing knows whether they
    /// were sent.
    case lostChangesMayBeUnsent(URL)
    /// This device isn't retired, since a newer program has written to the bucket. So no listing
    /// can tell whether the bucket lacks what this device holds.
    case listingNeedsUpgrade(URL)
    /// Something has changed since the caller looked at the graph.
    case lookAgain
    /// The folder has the name of a graph that is being deleted, and holds another one, or one that
    /// isn't marked so.
    case notRemoved(URL)

    public var description: String {
        switch self {
        case .prototypeDatabase:
            "This graph was made by an early test version of the program, whose format it no "
                + "longer uses (prototype-database)"
        case .clockAtItsEnd:
            "The clock of this graph is at the last time that it can hold, so no change can be "
                + "written after it. Its database is probably damaged (clock-at-its-end)"
        case .readOnly:
            "The graph was opened only to read (read-only)"
        case .wroteInvalidChange(let reason):
            "The program encoded this change wrongly, so it wasn't saved: \(reason). "
                + "This is a bug (wrote-invalid-change)"
        case .wroteWrongTag(let reason):
            "The program made this change wrongly, so it wasn't saved: \(reason). "
                + "This is a bug (wrote-wrong-tag)"
        case .damagedChange(let change):
            "The database is damaged: the change \(change) in its log can't be read "
                + "(damaged-change)"
        case .damagedDatabase(let what, let code):
            "The database is damaged: \(what) (\(code))"
        case .unsentMarksNotMended(let reason):
            "The index change_not_sent in the graph's database, which lists the changes to send, "
                + "couldn't be checked and corrected, so some changes may stay unsent: \(reason)"
        case .foreignDefinition(let what):
            "The database has something that no graph has, the \(what), and a rebuild refuses "
                + "because of it. Whoever made it has to remove it (schema-damaged)"
        case .rebuildRefused(let reason, let refusal):
            "\(refusal). The reason: \(reason)"
        case .lostChangesUnreachable(let reason):
            "The graph wasn't rebuilt, and is as it was before. Damage took changes out of its log "
                + "that a rebuild gets from the bucket again, which can't be read now: \(reason). "
                + "Rebuild the graph again after that (log-incomplete)"
        case .changedWhileRead(let change):
            "The change \(change.hex) wasn't applied, since a second reading of it gave other "
                + "bytes. If this comes again, the disk may be failing (changed-while-read)"
        case .rebuildNeedsUpgrade(let change):
            "The graph can't be rebuilt by this version: a newer one wrote the change "
                + "\(change.hex). Update the program (upgrade-needed)"
        case .notEnoughSpace(let change, let needed, let available):
            "Applying a change of \(Self.size(change)) needs about \(Self.size(needed)) of free "
                + "space, and the disk has \(Self.size(available)) (not-enough-space)"
        case .positionsUsedUp:
            "This device's log in the bucket is full, so nothing more can be sent under its id. "
                + "Its status there is probably wrong. ge sync rejoin gives the device a new id "
                + "(positions-used-up)"
        case .blobTooLarge(let bytes):
            "The data is \(bytes) bytes, and a graph can hold at most "
                + "\(ContentStore.maximumSize) in one node (blob-too-large)"
        case .graphMoved(let directory):
            "The graph that was opened at \(directory.path) was moved away from there, so nothing "
                + "was saved. Open the graph again where it is now (graph-moved)"
        case .blobMissing(let hash):
            "The data \(hash.hex) isn't on this device (blob-missing)"
        case .blobDamaged(let hash):
            "The file of the data \(hash.hex) is damaged (blob-damaged)"
        case .inlineDataDamaged(let hash):
            "The data \(hash.hex) is damaged in the graph's database. ge sync rebuild gets it "
                + "from the graph's log, if that is intact (inline-data-damaged)"
        case .notSynced:
            "The graph isn't synced with a bucket. ge sync add syncs it (not-synced)"
        case .retiredDevice:
            "This device was retired from the graph, so it no longer syncs. It can rejoin as a new "
                + "device with ge sync rejoin (device-retired)"
        case .ownDevice:
            "This is the device itself. To retire it, run ge sync retire without a device "
                + "(own-device)"
        case .deviceNotFound(let text):
            "This graph has no device with the id or name \(text). ge sync status lists its "
                + "devices, and an id needs at least its first 6 digits (device-not-found)"
        case .severalDevices(let text, let lines):
            "Several devices of this graph have the id or name \(text). Use enough digits of the "
                + "id of one of them (several-devices):\n"
                + lines.map { "  \($0)" }.joined(separator: "\n")
        case .deviceHasNoStatus(let device):
            "The bucket has no usable status of the device \(device), so there is nothing to retire "
                + "(device-has-no-status)"
        case .bucketLacksChanges(let count, let directory):
            "This device wasn't retired, since the bucket lacks "
                + (count == 1 ? "1 change" : "\(count) changes")
                + " that this device holds, maybe as the only one. "
                + "\(shellCommand("ge sync repair", shellQuoted(directory.path))) sends what the "
                + "bucket lacks. With --force it is retired without that (changes-missing)"
        case .lostChangesMayBeUnsent(let directory):
            "This device wasn't retired, since damage took changes out of its log, and nothing "
                + "says whether they were sent. "
                + "\(shellCommand("ge sync rebuild", shellQuoted(directory.path))) gets back what the "
                + "bucket has of them, or says what helps. With --force it is retired without that "
                + "(log-incomplete)"
        case .listingNeedsUpgrade(let directory):
            "This device wasn't retired, since a newer version of this program has written to the "
                + "bucket, so this one can't tell whether the bucket lacks anything that this device "
                + "holds. Update this program and retire the device then, or use "
                + shellCommand("ge sync retire", shellQuoted(directory.path), "--force")
                + ", which says what it couldn't check (upgrade-needed)"
        case .notRemoved(let directory):
            "The folder \(directory.path) has a name that only a graph gets that is being deleted from "
                + "this device. But its database is gone, is that of another graph, or doesn't say that it is "
                + "being deleted, so the folder stays, with what is in it now (graph-not-removed)"
        case .lookAgain:
            "This graph, or what other devices have sent, has changed since it was looked at, so "
                + "more could be lost than was said. Nothing was changed. Try again (look-again)"
        }
    }

    package static func size(_ bytes: Int64) -> String {
        bytes.formatted(.byteCount(style: .file).locale(english))
    }

    /// The texts are in English wherever the user is, so their numbers are too.
    static let english = Locale(identifier: "en_US")

    public var errorDescription: String? { description }
}
