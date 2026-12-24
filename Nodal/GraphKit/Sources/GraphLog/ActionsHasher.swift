import Foundation
import GraphEncryption
import GraphStore

/// Hashes the actions of a change, one after another, for its id
/// (docs/storage-sync-next/operations.md, The id of a change). **Permanent**
/// for every format version.
package struct ActionsHasher: Sendable {
    private var hasher = ContentHasher()

    package init() {}

    /// Adds the next action. The content that a set-data carries counts as its
    /// hash.
    package mutating func add(_ action: CBOR, encoding: Data) {
        if action.entry(0)?.unsignedValue == 5, let content = action.entry(4)?.bytesValue {
            let hash = ContentHash(of: content)
            hasher.update(action.setting(4, .bytes(hash.bytes)).encoded())
        } else {
            hasher.update(encoding)
        }
    }

    /// What stands under key 5 in the map that gives the id.
    package var item: Data { CBOR.bytes(hasher.hash.bytes).encoded() }
}

extension ChangeID {
    /// The id of the change whose map, with the hash of its actions in place
    /// of the actions, was hashed.
    package init(of map: ContentHasher) {
        self.init(uncheckedBytes: Data(map.hash.bytes.prefix(Self.byteCount)))
    }
}
