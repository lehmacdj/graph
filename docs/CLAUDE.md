# Storage and sync docs

## Which file is right

- The specification of the design to build is `storage-sync-next.md` (how to read it, what has been checked, and the list of chapters) and its chapters in `storage-sync-next/`. It is the only place for new rules. `storage-sync-next/open-questions.md` lists every open question and `storage-sync-next/choices-made-by-agents.md` every agent choice. Read only the chapters a task needs.
- `storage-sync-decisions.md` records who decided what, when and why, with the alternatives rejected and the measurements the reasons rely on. Each entry points to the section of the specification that states its rule; the log states no rules and lists no open questions. If the specification contradicts a decision there that no later answer has changed, fix the specification. The specification's Open questions define the groups they are sorted by (what a wrong answer costs), and its Choices made by agents states the conditions for agent choices. Both files win over the drafts (their questions and recommendations included), the audit and the reviews. The prototype's specification, `docs/storage-sync.md`, is only in the history: read it with `git show 809106c0:docs/storage-sync.md`. The drafts refer to it by that name. The "archive log" in some drafts is an older version of the decision log: `git show 809106c0:docs/archive/storage-sync-decisions-2026-11-04.md`.
- `storage-sync-drafts/*-v2.md`, `devices.md` and `types-extensions.md` hold the detailed designs and the full text of the open questions. `spec-audit.md` is a snapshot and is no longer updated.

## Checking

- Run `python3 docs/check-docs.py` before every commit that touches these docs, and fix what it reports. It checks markers against entries, answered slugs, change notes and links with their anchors.

## Recording an answer

- Record what the owner said. If your reading differs from their words, or the answer is ambiguous, ask first. Say which parts you worked out from the answer rather than heard from the owner.
- Do all of this in one commit. In the specification, put the rule in the chapter text and remove the question's markers and its entry in `open-questions.md`. In the decision log, add a short entry to Part 1 (the decision, who made it, when, why, the alternatives rejected, and a pointer to the rule in the specification), correct any older entry that it changes (an "open:" link to the question included), and add its slug to "Answered questions of the specification" in the index.
- Search for everything else the answer affects in both files, including recommendations that assumed a different answer. Don't update the drafts.
- In both files, state only the current rule. Put how it changed in the commit message, not in dated notes ("Refined …", "this used to say …"). Keep the reason a design was rejected, and who decided and when.
- Keep paragraphs short, so that diffs are easy to check. Give new entries descriptive names, not new letter-and-number codes.

## Writing the specification

- A marker covers only the sentence or bullet it ends. Put decided and undecided claims in separate sentences or bullets, each undecided one ending in its own marker. A `(permanent)` claim that depends on an open question needs the marker too.
- Everything that needs the owner has an entry in `open-questions.md`, in the group that matches what a wrong answer costs. The verification tracker holds the evidence and links to the entry; a choice for the owner that is stated only there, or only inside another entry, gets missed.
- Each open-question entry asks one decision. Split an entry that bundles several, even if each needs only a yes.

## Choices agents may make

- Agents may decide the items that can change at any time (the last groups of the specification's Open questions), following the conditions stated in its Choices made by agents. The owner's permission is recorded in the decision log, Part 1, Agent choices.
- Agents also settle questions of internal correctness, after a second agent has checked the rule. That excludes a rule that can lose edits or files, that changes what a user sees or does in a way they would care about, that is permanent, or that replaces a decision of the owner's. Such a rule is an agent choice like any other: it gets the marker and an entry (owner, 2026-12-23).
- Everything else goes to the owner.
- Mark each choice in the chapter where it applies, and list it in `choices-made-by-agents.md` with its alternatives, the reason and a link to the full analysis. Never present it as the owner's decision.

## Asking a question

- Check its facts first: read the code for claims about the code, primary documentation or SDK headers for claims about providers and platforms, and measure the owner's graph (read only) for claims about its data. For a subtle protocol rule, consider a small executable model. Claims about a design that isn't built yet are checked against the specification, the decision log and the drafts. Name anything you couldn't check.
- Find the decisive premise of each question: the fact that would change the recommendation if it were false. State it in the question with its exact source (file and line, documentation page, measurement, or model and its output). If it is unchecked, say so and how the answer depends on it. For questions before the format freeze or before real data syncs, have a second agent, which didn't write the question, check that each cited source establishes its premise before the owner sees it.
- Before asking, bring any explainer or draft that the question links to up to date with the specification, or link to the specification instead.
- Ask one conversation at a time, in the order listed at the top of the first group of Open questions that has entries left. When a group has no list yet, write one first: put three to five related questions in each conversation, those whose answer settles others first, and check the suggested place of each New one. Look for one simpler rule that would answer several entries at once.
- Before the owner arrives, have the next conversation ready: premises checked, a recommendation for each question, and a page under the gitignored `tmp/` that the owner can answer from and then discard. Remove a conversation from the list when its answers are recorded.
- Ask one decision per question, short enough that the owner can answer it in one read:
  0. The problem as a concrete example: what goes wrong for the user, and how it comes about. Check first whether version 1 needs a rule for it at all.
  1. A plain title, and what changing the answer later would cost (a format version, a migration, or nothing).
  2. The question in a sentence or two that makes sense on its own. Say what a rule does instead of citing its code; a code may follow in parentheses.
  3. The recommendation and its main tradeoff.
  4. A short example with real devices and numbers, if it helps.
  5. The options, each with its lasting complexity first, then effort and runtime cost. Include refusing the case, or leaving it out of version 1, wherever that is sound, and say what it gives up. Say so if a stricter choice can be relaxed later without a format change.
  6. The decisive premise and its source, and what was checked and what wasn't.
- Include every edge case that separates the options, even if that makes the question longer. Put the rest of the analysis where the entry's Details link points; if that draft is out of date, write a new note under `storage-sync-drafts/` and link it from the entry.
