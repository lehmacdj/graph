# Merge semantics

## State is a function of the operations

The state of a graph is a function of its set of operations, whatever order they were applied in. Each action's effect is independent of that order, including relative to operations that causally follow it. The order of one device's operations only decides when each can be applied, not the result.

Whether each action must also be idempotent is not settled. The reason for that requirement was applying operations again after an upgrade, which never happens. [OPEN: idempotence-requirement]

**Unions.** The operations of two graphs may be put together. The union of two logs is a log, and its state is what the two histories give as concurrent edits:

- A fact that both had is one fact with several tags, and a system node that each had is one node.
- A node whose data differs on the two sides has both sides' versions, which is an ordinary conflict.
- A removal acts only on what its writer saw, so a fact added on the other side survives it.
- A node's creation time is the earliest that either side recorded.
- Plain labels with the same text are twins (see Label text and twins).

Rebuilding and recovery says how a merge of two graphs builds this union.

The [Lean proofs](../storage-sync-verification.md#merge-semantics) check order independence for live tags and node time accumulation, and the condition under which a snapshot can omit tombstones.

## Adds, removals and tombstones

Edges, node tags and data versions follow one rule, over one space of tags **(permanent)**:

- An add-edge, add-node or set-data action creates a fact under the action's own tag.
- A tag is **killed** when any applied action lists it: in a removal's removed tags, or in a set-data's replaces list. It is killed wherever it is, whether it belongs to an edge, a node or a data version, and whatever node or edge the listing action names.
- A fact is **live** while its action has been applied and its tag has not been killed.
- A set-data first kills the tags it lists, then adds its version unless that version's own tag has been killed. The order matters only to an action that lists its own tag, which no correct writer writes. Such a version is never live.

**Removals before adds.** Operations from different devices may arrive in any order, so a tag may be killed before the action that creates it arrives. Every killed tag is recorded as a **tombstone**, and a fact whose tag has a tombstone is not made live when it arrives. The killed tags form a set that only grows, so replaces lists need no merging. Writing and applying changes says when a device may forget a tombstone.

## Edges

Edges are an add-wins observed-remove set. An edge `(source, label, sink)` exists while at least one of its tags is live. A remove-edge lists the tags of the edge that its writer saw, and kills exactly those. An add that the writer had not seen has another tag, so the edge survives: when in doubt, keep the edge. An edge that survives a removal is easy to remove again.

Renaming or moving an edge removes the tags seen and adds a new edge. Concurrent renames of one edge, or concurrent moves, therefore leave both new edges. The user sees both and removes one.

## Explicit adds and ensure writes

**Explicit adds always add.** An add that the user asks for, such as inserting an edge or adding a node, writes a fresh tag even when the fact already exists. So it survives a concurrent removal that did not see it.

**Ensure writes stay quiet.** A write that only makes sure a fact exists writes nothing when it already exists. These are the system nodes and their edges, and the add-node actions for the endpoints of an inserted edge or for a node whose data is set.

**Commands change only what changes.** A command that rearranges facts (merging, renaming, moving or deduplicating) never removes and re-adds a fact that stays, and never sets a node's data to the value it already has. Such a write would undo concurrent edits on other devices: a concurrent removal of the edge, or a concurrent change of the data. A conflicted node has no single value, so a write that resolves its conflict is always written. Commands that rearrange facts says which edges each command writes as explicit adds, even when they already exist.

## Node existence

A node exists if any of these holds **(permanent)**:

- it is the origin;
- it has a live node tag;
- it is the source or sink of a live edge;
- it is the label of a live edge;
- it has a current data version with a hash.

Node tags follow the same add-wins rule as edges. A remove-node kills the node tags that its writer saw.

Inserting an edge also writes an add-node for each endpoint that doesn't exist yet, so the endpoints stay when the edge is removed later. Touching a node that doesn't exist, or setting its data, writes an add-node too. A disconnected node may therefore stay, and may still hold data. Collecting fully disconnected nodes may come later.

The fixed system nodes are ordinary nodes. Labels and system nodes says which programs create the missing ones, and when.

## Deleting a node

Deleting a node is one change. It writes:

- a remove-edge for every live incident edge, in both directions;
- a remove-edge for every live edge that the node labels;
- a remove-node for its live node tags;
- a set-data with a `null` hash that replaces the versions the writer saw, always: even when the node has no data, or when its only versions are deletions. [OPEN: deletion-leaves-a-mark]

The last of these means that a concurrent edit of the data always becomes a conflict with the deletion. With the recommended query, it also means that every node which survives its deletion with no edge leading to it can be found. The stored notice misses such a node if none of its current versions has a hash, for example if only a new edge out of it keeps it. [OPEN: deletion-leaves-a-mark]

If another device concurrently adds an edge to or from the node, or one that the node labels, the edge survives, and the node with it. If another device concurrently sets its data, both the edit and the deletion are current versions. The node then still exists, in conflict. The user chooses between the edit and the deletion. Data that was edited in conflicting ways points to a larger divergence than an edge that survives a removal, so it is never resolved silently.

Data conflicts in use says how nodes that survive a deletion are shown, and Labels and system nodes says what deleting a label node does.

## Node data

**Node data is a multi-value register.** A data version is one set-data, identified by its tag **(permanent)**. A version is **current** while it is live. Each set-data lists the versions it replaces, so the current versions are a function of the operations applied. Versions that saw each other are ordered by their replaces lists, and concurrent versions stay side by side. No clock decides between them.

**A deletion is a version.** It stays current until something replaces it. If it only killed the versions it saw, an edit written concurrently would arrive alone and win silently.

**Equal contents are one value.** A content is a hash or the deletion. A node's value is read from the distinct contents of its current versions:

| Distinct contents | The node's value |
|---|---|
| none, or only the deletion | no data |
| exactly one hash | that content |
| two or more (hashes, or a hash and the deletion) | in conflict between those contents |

So two devices that concurrently write the same content, or that both delete, make no conflict. The register still keeps both tags, and the next write replaces both. This is a rule for reading, not part of the format. A replaces list names tags and not contents, because naming contents would also kill a version with that content that the writer never saw.

Conflicting data is shown with every version and never resolved silently.

**What writers write:**

- A set-data replaces exactly the versions of its node that its writer saw. A command that reads and writes in one transaction lists the versions current in that transaction. `vi` lists the versions that it read before the editor started. The app lists the versions it showed when the user acted. What either does when the database has taken a new identity since it read them is not settled. [OPEN: captured-tags-after-new-identity] A version that arrived meanwhile then stays current and the node is in conflict.
- A writer never lists a version that it did not see, since that would silently drop a concurrent edit.
- A write that would not change the value writes nothing, provided the node is not in conflict. On a conflicted node, choosing a version always writes, even when that version is already one of the current ones. Deleting a node's data writes nothing when it has none. Deleting the node itself follows Deleting a node.
- Resolving a conflict writes one new version with the chosen content, or a deletion, that replaces all the versions the writer saw. It needs no download. It does not only kill the other versions: two devices that resolved one conflict in opposite ways would then kill each other's choice and leave no data. With new versions, their two choices are in conflict again.
- A change may hold several set-data actions for one node, each with its own replaces list.

A conflict is never represented as an automatic split into several nodes. Splitting is an explicit command. Data conflicts in use says how versions are named, shown, resolved and split.

**Lone deletions are kept.** A node whose only current versions are deletions keeps them in the local tables and in snapshots. No device drops them on its own. [AGENT CHOICE: lone-deletion-versions]

## Node times

Every node has a creation time and a modification time. Both are functions of the valid operations applied, so they are the same on every device that has applied the same operations. They don't depend on which facts are still live. The local tables cache them, and snapshots carry them. Edges have no times of their own. Their operation's timestamp is enough. The graph itself holds no date tree.

- **Creation time:** the earliest time given by any add-node of the node. An add-node gives its own time field, clamped to its operation's timestamp, when it has one. Otherwise it gives its operation's timestamp, unless the operation has the import flag, in which case it gives none.
- **Modification time:** the latest of two kinds of time. The first is the timestamp of every operation without the import flag that has an action which touches the node. The second is every time field of the node's add-node actions, clamped in the same way. [OPEN: import-creation-times]
- **What touches a node:** an add-node, remove-node or set-data touches the node it names. A remove-edge touches the edge's source and sink, but not its label. An add-edge does the same. [OPEN: label-touched-by-add] An action touches these nodes whatever happens to the tags it adds or lists, and it touches no other node.
- **Clamping** compares with the change's timestamp.
- A time that nothing gives is unknown. In particular, imported nodes without a date get no time from the import, and neither do imported edges and data.
- What creation time a node has when no add-node action ever named it is not settled. [OPEN: creation-time-without-add-node]
- Times are kept for every node that any applied operation touched, whether or not the node exists now. If they were dropped with the node, the times of a node that reappears would depend on the order in which operations arrived, and on whether the device started from a snapshot. [OPEN: deleted-node-times]

The original creation of every node must stay in the history, so that creation times remain part of it.

The node-file import gives each node its earliest instant from the date tree as its creation time. Imports, types and migration says which times it writes.

## Label text and twins

**Writers normalize.** A label's text is the data of a node: of the plain label itself, or of a name node. Every writer converts label text to Unicode NFC before writing it. The data is exactly the UTF-8 bytes of that text, with no U+0000. The text may have any length. Beyond the writers' 1 KiB default for inline content, it is a blob like any other data. Tag names are label text, so they are normalized too, in the app as well.

After that, texts are compared exactly, as their bytes. Labels that are not NFC in node files change when they are imported. This rule binds writers and is not checked by the format. A label's text can also be edited as ordinary data, and Labels and system nodes says what happens to text that is not normalized, and which bytes count as a label's text.

**Matching by hash.** A typed text is converted to NFC and matched by its SHA-256 hash, through the index on the hashes of current versions. So a label is found, used and not duplicated even where its content hasn't been downloaded. Showing the text, or testing it against a pattern, needs the content.

**Twins.** Two plain labels with the same text are **twins**. They arise when two devices create the same plain label concurrently, or when two graphs are put together. The merge knows nothing of twins: they are separate nodes with separate ids, data and edges, and `(s, P1, o)` and `(s, P2, o)` are two edges with their own tags. Nothing merges twins automatically.

Readers compare plain labels by hash, count twins as one label and read them together. A writer uses one of them, the one whose id comes first in code point order. Because this is a rule for reading, it can't affect whether devices converge. `mg` folds twins by hand (see Commands that rearrange facts). Labels and system nodes says how commands treat them.
