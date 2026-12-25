# Open questions

Sorted by when each must be answered, which follows what a wrong answer would cost later. Each group's heading says what that cost is. The independent check of this order is recorded in the [decision log](../storage-sync-decisions.md#how-open-questions-are-sorted). Entries marked "New" either came up while this document was written, or are known items that were narrowed, moved or given a place here. Their place is only a suggestion.

**The next conversation.** Six questions from a look at what version 1 could regret once its format is frozen:

1. [waiting-for-clocks](#waiting-for-clocks): the one fault that the owner would notice.
2. [ignorable-keys](#ignorable-keys): it settles how costly it is to add something later, so it bears on the last three.
3. [kills-of-other-facts](#kills-of-other-facts): independent of the others.
4. [program-in-changes](#program-in-changes)
5. [time-zone-in-changes](#time-zone-in-changes)
6. [naming-what-was-seen](#naming-what-was-seen): it matters less if the second is accepted.

Agents settle entries that concern only internal correctness (see [Choices made by agents](choices-made-by-agents.md)), and the rest goes to the owner.

## Before the format is frozen

A wrong answer here needs a new format version. Some of these need only a yes.

### waiting-for-clocks

- **New:** From a look at the format before the freeze (2026-12-24).
- **Problem:** Your Mac's clock is ten years ahead while you make one edit, and is then corrected. Its clock state never goes back, so every later edit of that Mac is dated 2036 too. Your iPhone receives them and holds each one back until 2036. No notice tells you. Only `ge sync status` on a Mac counts the edits that wait.
- **Question:** Should devices apply every edit as soon as it arrives, whatever its date?
- **The text assumes:** No. An edit dated more than a minute ahead of the receiver's clock waits until that time, as decided on 2026-10-22.
- **Recommendation:** Yes, together with a rule for dating: a new edit gets a later time than what the device has seen only as far as that is at most a minute ahead of its own clock. The main tradeoff is in the history: a later view of the graph "as it was on March 3" can show an effect without its cause, such as a photo in an album that has no name yet, if a clock was wrong around then. As long as any two devices' clocks differ by less than a minute, and none is set back by more than that, this can't happen. From a few minutes on it does: with one device five minutes off and quick edits, about 60% of the views in a model were wrong. Today's rule prevents it at any difference. Version 1 has no such view.
- **What happens in the example:** One edit has the wrong year, and every device shows all edits. The nodes that it touched say "modified 2036" on every device, and no later edit corrects that. Today that shows only on the Mac until 2036.
- **What goes away:** Waiting for a time, waking up for it, and the check of dates in a rebuild.
- **Alternatives:**
  - *Keep waiting, with warnings.* A program asks before it writes an edit whose date is far from what it knows, and the other devices say that edits wait. More rules, and what slips through is still hidden for years. A graph that wasn't edited for long looks like a wrong clock.
  - *Keep waiting, but let a corrected clock go back.* Only the one wrong edit is hidden until 2036, and later ones arrive. Views of the past can then be wrong around that edit too. A rebuild on the Mac would hide that edit there as well, unless another rule prevents it.
  - *Keep it as it is.* No work. The example stays.
- **Changing it later:** The stored bytes are the same either way. The promise about views of the past is permanent, though, and devices with older programs would go on waiting.
- **Decisive premise:** Whether two devices agree on the graph never depends on the clock, so waiting protects only views of the past. The text says so ([What the clock is for](identifiers-and-clocks.md#what-the-clock-is-for)), and a proof of the merge uses no clock.
- **Checked:** The hidden edits, with the engine. The recommended rule, in a model with 300 random histories, and in 1,500 random runs of a copy of the engine with clocks up to ten years off, with rebuilds, crashes, losses, merges, moves and retiring. All devices ended with the same graph, every edit was shown unless the bucket or a disk had lost it, and no rebuild changed anything. Two runs failed, and 31 seemed to lack edits, through faults of the test program, and pass with those corrected. With today's rule, 28 of 30 runs failed. `ge`, the app and real clocks weren't tested with the rule.
- **Details:** `tmp/agent-runs/removals/heads/REPORT.md`, section 5; [decision log](../storage-sync-decisions.md), 4.1

### ignorable-keys

- **New:** From a look at the format before the freeze (2026-12-24).
- **Problem:** In two years, a new version of the app stores one more detail with each edit, such as the app that a link was shared from. Your iPad still has the old version. It doesn't know the detail, so it holds back every new edit until you update it.
- **Question:** Should the format reserve room for details that older programs may ignore?
- **The text assumes:** No. Anything unknown makes the whole edit wait. You decided on 2026-11-27 that unknown keys wait, and on 2026-12-05 that no rule limits what a new field may mean: a later format version could mark fields as ignorable. A yes changes the second decision. What is new is that programs installed before such a version would still hold its edits back.
- **Recommendation:** Yes: the keys 128 to 255, in an edit and in each of its actions. Every other unknown key goes on waiting. The main tradeoff is a permanent rule about what may stand there: nothing that changes the graph, that makes an edit invalid, or that promises a file. That holds for a wrong value of such a key too.
- **Alternatives:** *Leave it to a later format version,* as decided. One rule less. Each new detail then makes devices wait that aren't updated, or needs a second place to store it.
- **Changing it later:** Programs that are installed by then don't know the range, so they would still hold edits back. The gain comes only once all are updated.
- **Decisive premise:** Two devices, one of which knows such a detail, end with the same graph. That follows if the rule above is kept, since both apply the same actions. An agent read the code of both programs for it. No test ran.
- **Details:** [Unknown operations wait](unknown-and-invalid-operations.md#unknown-operations-wait), [decision log](../storage-sync-decisions.md#blobs-and-evolution-batch-6)

### kills-of-other-facts

- **New:** From a look at the format before the freeze (2026-12-24).
- **Problem:** You remove a tag from a photo. The removal says which edge it means, and lists the ids of the adds that made it. Because of a bug, one listed id belongs to another photo's data. Every device then deletes that data too, and nothing tells you. The old content stays in the history.
- **Question:** Should every device ignore a listed id that belongs to something else than the removal names?
- **The text assumes:** No. Every listed id counts. You accepted that for the lists of replaced data on 2026-12-06. This danger wasn't weighed then.
- **Recommendation:** No. Both programs will check their own edits when they write them ([Writing a change](writing-and-applying-changes.md#writing-a-change)). The main tradeoff: the check doesn't help if a device's database is damaged, or if another program without the check writes to your graph.
- **Alternatives:** *Yes, a permanent rule for readers.* It covers those two cases as well. Each remembered removal then also keeps what it named, and both programs need another table layout, a rebuild of existing databases, and new test results. Up to 5.4 MB for 100,000 listed ids whose adds arrive later, in place of 1.0 MB.
- **Changing it later:** The check can be improved at any time. For example, the engine could compare each edit with the history before it uploads it, which would catch a damaged database too. After the freeze, the permanent rule needs a new format version: the bytes would be the same, so old and new programs would show different graphs.
- **Decisive premise:** The check catches a wrong id whenever the database is sound. In 50,000 random histories with a careless writer it always gave the same graph as the permanent rule. Without it, 48,633 differed.
- **Checked:** In a model, repeated by a second agent. Its histories had only valid edits that apply at once. Neither program has the check yet.
- **Details:** `tmp/agent-runs/removals/same-fact/REPORT.md`

### program-in-changes

- **New:** From a look at the format before the freeze (2026-12-24).
- **Problem:** In a year, you learn that one version of the app wrote wrong dates for a week. You want to find the edits it made. An edit says which device wrote it, but not which program or version.
- **Question:** Should each edit say which program and version wrote it?
- **The text assumes:** No.
- **Recommendation:** Yes, as a short text such as `ge 1.4.2`. The main tradeoff is about 10 bytes for each edit, 1.2 MB for the simulated year of 124,000 edits, on every device and for good.
- **Alternatives:** *No.* A bad version's edits can then only be guessed from the device and the time.
- **Changing it later:** Easy if older programs may ignore details, and otherwise each edit waits on devices that aren't updated. Edits written before then never say it.
- **Decisive premise:** Nothing else in an edit says it. The list of fields in [The operation map](operations.md#the-operation-map) has the device, but no program.
- **Details:** [The operation map](operations.md#the-operation-map)

### time-zone-in-changes

- **New:** From a look at the format before the freeze (2026-12-24).
- **Problem:** You add a photo in Tokyo at 9 in the morning on December 25. Back in New York, your graph says December 24, 7 in the evening. It can't show the time that your clock showed, since nothing recorded where you were.
- **Question:** Should each edit say how far the device's local time was from UTC?
- **The text assumes:** No. Dates are shown in the time zone of the device that shows them.
- **Recommendation:** Yes, only for showing dates, never for order or the times of nodes. The main tradeoff is 2 to 4 bytes for each edit, at most 0.5 MB for the simulated year, for something that version 1 doesn't show yet.
- **Alternatives:** *No.* One field less, and dates of trips stay in the time zone that you read them in.
- **Changing it later:** As for the program: possible, but only for edits written from then on. The import has none in either case.
- **Decisive premise:** A time is stored as milliseconds since 1970 in UTC, without a zone ([Integers](identifiers-and-clocks.md#integers)).
- **Details:** [The operation map](operations.md#the-operation-map)

### naming-what-was-seen

- **New:** From a look at the format before the freeze (2026-12-24).
- **Problem:** Your Mac makes an album, and your iPhone adds a photo to it. Years later, you look at the graph as it was that day. If the Mac's clock was ahead then, the view can show the photo in an album without a name. An edit that named the edits its device had already seen would settle that. A deletion does name what it deletes.
- **Question:** Should version 1 leave that out?
- **The text assumes:** Yes. An edit names only the one that its own database wrote before it.
- **Recommendation:** Yes, leave it out. The main tradeoff: views of the past stay uncertain around a wrong clock, also for later versions, for all edits written until the list is added.
- **What the list would give:** Views without an effect that lacks its cause. They would still be wrong in another way. Depending on how a view is made, 47% too much is shown after a clock that was behind, or 33% is missing after one that was ahead, in a model with many wrong clocks.
- **Alternatives:** *Add the list.* It is short, about 1.0 to 1.5 ids on average, and up to 3.8% more history in the simulated years. A single edit can name thousands after a bucket lost many. Both programs need another table, and after some merges every device would say that an edit is missing, maybe for good. A program that leaves something out can't be found out.
- **Changing it later:** If older programs may ignore details, the list can be added as such a detail. Otherwise each new edit waits on devices that aren't updated.
- **Decisive premise:** Nothing in version 1 needs the list. The state of the graph doesn't, no command shows the past, and the notices about lost edits gain little: in 43,380 looks with losses, 33 were reported only with it.
- **Details:** `tmp/agent-runs/removals/heads/REPORT.md`

## Before real data syncs

No format change, but devices could disagree, or data could be lost. Some of these need only a yes before such operations enter real history.

No question is left in this group.

## Before the owner's graph is migrated

The migration writes the answer into history.

No question is left in this group.

## Can change at any time, but not chosen

These can change at any time, without a format change or a migration, so agents may decide them under the conditions in Choices made by agents. Those that change what the owner sees, or a decision of theirs, go to the owner.

No question is left in this group.

## Reserved for the owner

These could change at any time too, but the owner has said they want to think about them, or the answer would change a decision of theirs.

No question is left in this group.
