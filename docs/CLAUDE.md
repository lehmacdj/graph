# Storage and sync docs

## Which file is right

- `storage-sync-decisions.md`: Part 1 states what is decided. Where a draft, the audit or a review disagrees with it, Part 1 is right. Part 2 lists what is open; its "Order of answering" section says what to ask next.
- `storage-sync.md` describes what the code does today, and will be rewritten once the format is frozen.
- `storage-sync-drafts/*-v2.md`, `devices.md` and `types-extensions.md` hold the detailed designs and the full text of the open questions. `spec-audit.md` is a snapshot and is no longer updated.

## Recording an answer

- Record what the owner said. If your reading differs from their words, or the answer is ambiguous, ask first. Say which parts you worked out from the answer rather than heard from the owner.
- Put the rule in Part 1 under its topic, and remove the question from Part 2, in the same commit. Never leave a rule only in Part 2.
- Search for everything the answer affects: other Part 1 entries, the drafts' spec text, and recommendations that assumed a different answer.
- In spec text and Part 1, state only the current rule. Put how it changed in the commit message, not in dated notes ("Refined …", "this used to say …"). Keep the reason a design was rejected, and who decided and when.
- Keep paragraphs short, so that diffs are easy to check. Give new entries descriptive names, not new letter-and-number codes.

## Asking a question

- Check its facts first: read the code for claims about the code, primary documentation or SDK headers for claims about providers and platforms, and measure the owner's graph (read only) for claims about its data. For a subtle protocol rule, consider a small executable model. Claims about a design that isn't built yet are checked against the decision log and the drafts' spec text. Name anything you couldn't check.
- Ask by the order in Part 2, with related questions together and one decision per question. Aim for 150 to 250 words each:
  1. A plain title, and what changing the answer later would cost (a format version, a migration, or nothing).
  2. The question in a sentence or two that makes sense on its own. Say what a rule does instead of citing its code; a code may follow in parentheses.
  3. The recommendation and its main tradeoff.
  4. A short example with real devices and numbers, if it helps.
  5. The options, each with its lasting complexity first, then effort and runtime cost. Include refusing the case, or leaving it out of version 1, wherever that is sound, and say what it gives up. Say so if a stricter choice can be relaxed later without a format change.
  6. What was checked and what wasn't.
- Include every edge case that separates the options, even if that makes the question longer. Put the rest of the analysis in the draft.
