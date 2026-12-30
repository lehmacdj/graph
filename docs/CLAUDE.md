# Storage and sync docs

## Which file is right

- The specification is `storage-sync-next.md` (how to read it, and the list of chapters) with its chapters in `storage-sync-next/`. It is the only place for rules and their reasons, with one exception: where a chapter names a definition in `formalization/lean/`, that definition is the exact rule, and changes like the specification. Comments there say only what the code can't: units, error codes, reasons. Read only the chapters that a task needs.
- `storage-sync-next/open-questions.md` lists what the owner still has to answer. `python3 docs/check-docs.py --choices` lists what agents chose, with the places in the chapters.
- `ideas-for-later.md` holds ideas for features that nobody has designed, in a sentence or two each. Put such an idea there, and no rule or condition for it into the chapters.
- `storage-sync-formalization.md` holds the evidence and what is left to check. It states no rules.
- `reading-list/` shows the owner each rule with the tests that check it. `scripts/merge.sh` writes it on `main` when it lands commits. Never edit or regenerate it: on other lines it may be out of date, and commits that touch it are refused.

## Changing the specification

- Docs are for the why, and for invariants that can't be gleaned from the code. What somebody can find out from the code and its tests doesn't belong here. An invariant that two programs or later versions must keep, such as what is stored, does.
- Check claims about what is built against the code and its tests.
- Changing a rule marked `(permanent)`, or the bytes in the shared vectors (except `writer-tags.json`), takes a new format version, which only the owner decides.
- State only the current rule, with the reason and the rejected alternatives that somebody might suggest again. How it changed goes into the commit message, not into notes ("Refined …", "this used to say …").
- Keep paragraphs short, so that diffs are easy to check. Use descriptive names, not letter-and-number codes.
- A marker (`[OPEN: name]`, `[AGENT CHOICE: name]`, `(permanent)`) covers only the sentence or bullet that it ends, so put decided and undecided claims in separate ones. A `(permanent)` claim that depends on an open question needs its `[OPEN: name]` marker too.
- Before every commit that touches these docs, run both and fix what they report:
  - `python3 docs/check-docs.py` checks the markers, the entries of open questions, change notes, and links with their anchors.
  - `python3 formalization/check_rules.py` checks that the sentences quoted in the rules file beside each chapter (`storage-sync-next/<chapter>.toml`) are still in the chapter, or in the Lean file that a chapter points to. If you changed one, update the quotation and tell the session "graph formalization" which rule changed, so that it looks at the evidence again.

## Choices agents may make

- Agents may decide what can change at any time, and rules of internal correctness once a second agent has checked them. The owner decides it instead if
  - it is permanent, or changing it later would rewrite stored data or read it differently (an ordinary edge or data version that a command writes doesn't by itself count),
  - devices must agree on it, or the migration of the owner's graph would write it,
  - it can lose edits or files,
  - it changes what a user sees or does in a way that they would care about, or
  - it replaces a decision of the owner's, the owner wants to think about it, or there is no clear recommendation.
- Mark each choice with `[AGENT CHOICE: name]` in the chapter where it applies, also one of internal correctness. Give the reason there, and the rejected alternative that somebody might suggest again. There is no other list. Never present it as the owner's decision, however old it is. Treat a rule without a marker as decided, and change what it says only after asking the owner. The missing marker doesn't prove that the owner said it: look in the history and the transcripts for that.

## Asking the owner

- Everything that needs the owner gets an entry in `open-questions.md`, one decision each. A question that only the formalization tracker or another entry mentions gets missed.
- Check the facts first, in the code or in primary documentation, and say what you couldn't check. Don't read the owner's graph unless the owner says so: if a claim about its data was never measured, say so, and what would settle it.
- Check whether a rule is needed at all. Start with a concrete example of what goes wrong for the user. Then ask one decision at a time, short enough to answer in one read, with the options (refusing the case among them, where that is sound), a recommendation and its main tradeoff, and what changing the answer later would cost.
- Name the fact that would change the recommendation if it were false, and its source. If the answer is needed before real data syncs or before the migration, a second agent checks first that the source says so.

## Recording an answer

- Record what the owner said. If the answer is ambiguous, or your reading differs from the words, ask first. Say which parts you worked out yourself.
- In one commit, put the rule and its reason into the chapter, remove the question's markers and its entry, and correct everything else that the answer affects, including recommendations that assumed another answer. The commit message says why, what was rejected, and that the owner decided it, with the session and the time of the answer.
