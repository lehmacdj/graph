import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore

/// The first-sync check (docs/storage-sync-next/encryption.md, Keys when a graph
/// is first synced, joined or merged): two copies of a local graph can be added at
/// once, and only one may fill the place in the bucket.
extension RemoteGraph {
    enum Claim: Equatable {
        /// The place is this device's own.
        case own
        case taken(GraphAlreadyExists.Found)
    }

    /// Whether nothing is in the graph's place.
    static func isEmpty(_ root: String, in bucket: any ObjectStore) async throws -> Bool {
        try await bucket.firstPage(prefix: root, maxKeys: 1).objects.isEmpty
    }

    /// Creates the directory with this device's id if the place is empty.
    /// Otherwise it finds out whether this device has done that before: only its
    /// own database knows the id, which was drawn when it was added.
    ///
    /// Throws `NewerRemoteFormat` if this program can't tell.
    func claim(for device: DeviceID) async throws -> Claim {
        var attempt = 0
        while true {
            attempt += 1
            let isEmpty = try await Self.isEmpty(root, in: store)
            var unclear: ObjectStoreError?
            if isEmpty {
                let directory = DeviceDirectory(graph: graph, devices: [device])
                do {
                    let result = try await store.put(
                        key(.directory),
                        .data(try keys.seal(directory.encoded(), as: .directory)), if: .absent)
                    if case .written = result { return .own }
                } catch let error as ObjectStoreError where error.mayHaveWritten {
                    unclear = error
                    try await retries.pause(attempt)
                }
            }
            do {
                switch try await self.directory() {
                case .found(let version):
                    switch version.content {
                    case .valid(let directory):
                        return directory.devices.contains(device) ? .own : .taken(.graph)
                    case .junk: return .taken(.damagedDirectory)
                    case .newerVersion(let number): throw NewerRemoteFormat.directory(number)
                    }
                case .absent, .unchanged: break
                }
            } catch let error as WrongGraphKey {
                return .taken(.otherKey(error.found))
            }
            guard isEmpty else { return .taken(.noDirectory) }
            // The create failed, or what refused it is gone again. Only a new
            // listing says whether it may be sent once more.
            guard attempt < retries.attempts else { throw unclear ?? DirectoryHasChanged() }
        }
    }
}

/// - Parameter graph: the id of the other graph, if it is known.
func mergeCommand(_ directory: URL, into graph: GraphID?, at remote: SyncRemote) -> String {
    let options = "--endpoint \(shellQuoted(remote.endpoint)) --bucket \(shellQuoted(remote.bucket)) "
        + "--prefix \(shellQuoted(remote.prefix))"
    let path = shellQuoted(directory.path)
    let command = graph.map { shellCommand("ge sync join --merge", path, $0.hex, options) }
        ?? "ge sync join --merge \(path) <graph id> \(options)"
    return command + " (and --region if the bucket needs another one than auto)"
}

/// The graph's place in the bucket isn't empty, and this device didn't fill it.
/// Nothing is sent there.
public struct GraphAlreadyExists: Error, Equatable, CustomStringConvertible, LocalizedError {
    public enum Found: Sendable, Equatable {
        /// Another copy of the graph syncs there.
        case graph
        /// The list of its devices was encrypted with a key that this copy
        /// doesn't use.
        case otherKey(KeyID)
        case damagedDirectory
        /// There are objects, and no list of devices.
        case noDirectory
    }

    public var graph: GraphID
    public var remote: SyncRemote
    /// That of the graph on this device.
    public var directory: URL
    public var found: Found

    public var description: String {
        let place = "\(remote) already holds"
        let merge = mergeCommand(directory, into: graph, at: remote)
        let elsewhere = "sync this copy with another prefix or bucket"
        let text = switch found {
        case .graph:
            "\(place) graph \(graph.hex), so another copy of it was added before. To merge this "
                + "copy into it, which can't be undone, run \(merge)"
        case .otherKey(let key):
            "\(place) graph \(graph.hex), encrypted with another key (\(key.hex)). To merge this "
                + "copy into it, which can't be undone, run \(merge) once this device has that key. "
                + "If no device has it any more, and no key code of it was saved, nobody can open "
                + "what is there: \(elsewhere)"
        case .damagedDirectory:
            "\(place) something for graph \(graph.hex), and the list of the graph's devices there "
                + "is damaged. If another copy of the graph syncs there, it repairs the list. Then "
                + "this copy can be merged into it, which can't be undone: \(merge). Otherwise "
                + elsewhere
        case .noDirectory:
            "\(place) objects for graph \(graph.hex), but no graph that can be joined, since the "
                + "list of its devices is missing. If another copy of the graph syncs there, it "
                + "writes the list again. Otherwise delete the objects if you don't need them, or "
                + elsewhere
        }
        return "\(text). Nothing of this copy was sent \(Self.code)"
    }

    static let code = "(graph-already-exists)"

    public var errorDescription: String? { description }
}
