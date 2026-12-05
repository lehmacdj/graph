# Changes

## The transaction model

A **change** is the graph's unit of atomicity: an ordered list of actions that one device makes in one local transaction. Changes are what the graph's history is made of, and the rules below say nothing about where a change comes from.

- Every device applies a change whole, in one transaction, or not at all. No device sees part of a change or bases an edit on part of one.
- A change's actions apply in the order the change makes them, and a device's changes apply in the order it made them.
- A change is written as one operation (see One operation per change). Its size is bounded only by the limits in Operations: Limits.
- A reader never needs to know what made a change.

## Mapping commands to changes

Which edits make up one change is the writer's choice. The format does not depend on it: a different mapping would change only the changes written afterwards.

One command is one change, and so is one user action in the app. Commands that run other commands make one change for each command they run:

- Each command of a `;` sequence is its own change.
- `at p cmd` runs `cmd` at each target of `p`, as a change of its own for each target.
- A URL import belongs to the change of the command that names the URL. Inside `at`, each target's import belongs to that target's change. So a failed command leaves nothing in the log. The downloaded blob may stay in the local blob store without an operation.

## One operation per change

Each change is one operation of the log **(permanent)**. So a change has one seq, and one timestamp in keys 3 and 4. A tag's index counts the change's actions across its whole action array (see Identifiers and clocks). The change is valid or invalid as a whole, from its bytes, and an invalid change applies as nothing (see Unknown and invalid operations).

Every seq ends a change. So version vectors, heads, `uploaded_seq` and cuts of the history may stand at any seq, and no rule needs to find where a change ends.

A change of any size is one object in the bucket. A segment that holds several operations stays small, and an operation too large for that travels alone in a segment of its own, sealed and opened chunk by chunk (see Object storage: Segments). Locally, an operation larger than the item cap is stored in rows of at most that size (see Local database: Schema), and programs decode it one item at a time (see Operations: Decoding).
