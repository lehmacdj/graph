# Unknown and invalid operations

## How a reader classifies a change

The first row that fits decides:

| What the reader finds | What happens |
|---|---|
| it has no id | it is skipped, with a notice (see Object storage: How readers check a segment) |
| a format version it doesn't know | it waits for an upgrade |
| version 1, with an action kind or map key it doesn't know, in the change or in an action | it waits for an upgrade |
| version 1, and anything else is wrong | it is invalid, and applies as nothing |
| version 1, and nothing is wrong | it is valid |

A change that has both an unknown kind or key and a known field that breaks a rule waits for an upgrade. Anything unknown waits first, and validity is judged only by a program that understands the whole change. This also holds when the broken field is the kind of an action that has an unknown key. [AGENT CHOICE: validity-details] The table above, the order of its rows and this paragraph are **(permanent)**, except that there is a notice.

Whatever the outcome, only this change is affected. No other change waits for it, those of the same device included.

## Invalid operations

**Validity depends only on the change's own bytes,** never on the graph's state, so every conforming reader that knows everything in the bytes agrees on it.

A reader applies an invalid change as if it had no actions **(permanent)**. The change counts as applied, and it is stored, sent and merged like any other. Its timestamp does not move the clock, and it gives no node any time. The engine adds an `invalid change` notice. So one bad writer can't stop anything.

**Checks before uploading.** The engine decodes and validates every change that names its current device id before uploading it, whichever program wrote it. That includes one which a copy of this database wrote and which a repair or a move sends again. Invalid changes of other devices are sent as they are. So is one that this device wrote under an earlier device id, before `ge sync add`, a merge or a rejoin, since nothing tells it from another device's. Its bytes are kept, but every reader applies it as if it had no actions. A change that waits for an update is sent too, since this program can't read which device wrote it. The engine keeps back only the one that fails, and sends the others, which can make other devices report it as missing or not sent yet. [AGENT CHOICE: held-back-changes] An `upload blocked` notice names the change, says that this edit isn't syncing, and asks for an update. If the check was wrong, the updated program uploads the change as it is. A device whose program wrongly took a change for invalid applies it at the next rebuild after the update (see Rebuilding and recovery: Rebuilding). Version 1 has no repair for one that really is invalid. Writing and applying changes says that writers also check each change when they write it.

## Unknown operations wait

**A change is never applied in part.** A change that a reader doesn't fully know is kept as its bytes and applied whole after an upgrade. Until then the reader doesn't judge its validity or apply any of it, not even the actions that it knows. This includes kind 0.

After the upgrade it applies by the ordinary rules, or as nothing if the newer program finds it invalid, as on every other device. The device never needs the full history to catch up.

Two consequences are accepted. A later edit can show before the one that waits. A new version of a node's data then shows alone and correctly, since it names what it replaces. And at the upgrade, applying the changes that waited alters the graph without a new edit.

**What the user sees:**

- While changes wait, `ge sync status` and the app show "N changes wait for an update", as one count, since the program can't read which device wrote them, and the engine records an `upgrade needed` notice. Local database says when it goes (see Sync state).
- After the upgrade, the engine adds an `applied after update` notice, which says which devices' changes then applied. It stays until the user dismisses it. There is no list of affected nodes.

Waiting is the careful choice, since a later program can still relax it. Treating unknown keys as invalid could not be relaxed, since an invalid change is dropped for good.

## Changing the format later

Anything permanent can change only with a new format version, which older readers keep but don't apply until they are upgraded. The three permanent keys and the computation of the id stay the same in every version. For now, anything new in a change, a further detail included, comes with a new format version. The owner treats the protocol as unstable until they have used it for a while, and as its only user finds a new version cheap. Readers keep an unknown action kind or key in a version-1 change until an upgrade, as they do an unknown version, so no edit is lost if a program breaks this rule.

No rule restricts what a new field may mean to its writer. None is needed, because version-1 programs pass on changes byte for byte. Readers ignore no field.
