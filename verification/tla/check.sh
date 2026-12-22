#!/usr/bin/env bash
set -euo pipefail

: "${TLA2TOOLS:?Set TLA2TOOLS to the path of tla2tools.jar}"
if [[ $TLA2TOOLS != /* ]]; then
  TLA2TOOLS=$PWD/$TLA2TOOLS
fi
cd "$(dirname "$0")"
# macOS mktemp ignores TMPDIR without a template.
work=$(mktemp -d "${TMPDIR:-/tmp}/graph-tlc.XXXXXX")
trap 'rm -rf "$work"' EXIT

checked=0
check_model() {
  local model=$1 policy=$2 expected=${3:-} status=0
  local name="$model ($policy)" message result states code
  if [[ -e $work/$policy.cfg ]]; then
    echo "Duplicate check for $policy.cfg" >&2
    exit 1
  fi
  touch "$work/$policy.cfg" "$work/$model.tla"
  [[ -z ${MODEL:-} || $MODEL == "$model" ]] || return 0
  [[ -z ${CASE:-} || $CASE == "$policy" ]] || return 0
  if ! grep -Eq '^(INVARIANTS?|PROPERT(Y|IES)) ' "$policy.cfg"; then
    echo "$name has no invariant or property to check" >&2
    exit 1
  fi
  case $expected in
    "")
      code=0
      result="passed"
      message="Model checking completed. No error has been found" ;;
    temporal=*)
      # TLC 2.19 doesn't name the failed temporal property in its log.
      # Require a single property on the last line of this config.
      expected=${expected#temporal=}
      if [[ $(sed -n '/PROPERT/,$p' "$policy.cfg") != "PROPERTY $expected" ]]; then
        echo "$name must check just the temporal property $expected" >&2
        exit 1
      fi
      code=13
      result="reproduced $expected violation"
      message="Temporal properties were violated" ;;
    *)
      code=12
      result="reproduced $expected violation"
      message="Invariant $expected is violated" ;;
  esac

  timeout --kill-after=3s 60s java -Xmx256m -XX:+UseParallelGC \
    -Djava.io.tmpdir="$work" \
    -cp "$TLA2TOOLS" tlc2.TLC -workers 1 -deadlock -metadir "$work/$policy" \
    -config "$policy.cfg" "$model.tla" > "$work/log" 2>&1 || status=$?
  states=$(awk '/^[0-9,]+ states generated, .* distinct states found/ {
    gsub(/,/, "", $4)
    print $4
  }' "$work/log")
  if [[ $status != "$code" || ! $states =~ ^[1-9][0-9]*$ ]] ||
      ! grep -Fq "$message" "$work/log"; then
    cat "$work/log" >&2
    echo "$name expected '$message' (exit $code), got exit $status" >&2
    exit 1
  fi
  if [[ ${TRACE:-0} == 1 ]]; then
    cat "$work/log"
  fi
  echo "$name: $result ($states distinct states)"
  checked=$((checked + 1))
}

check_model SnapshotRecovery current HistoryAvailable
check_model SnapshotRecovery retain
check_model RebuildReplay stable Stable
check_model RebuildReplay finish CanFinish
check_model RebuildReplay prefixOnly Stable
check_model RebuildReplay retainedOnly CanFinish
check_model RebuildReplay fallback
check_model CopyMarker marker NoResurrection
check_model CopyMarker lostResponse NoResurrection
check_model CopyMarker check NoResurrection
check_model CopyMarker hold
check_model InheritedPrefix absent temporal=Recovered
check_model InheritedPrefix reused Agreement
check_model InheritedPrefix inherit

check_model KeptIds kept-ids
check_model KeptIds kept-ids-all-sent
check_model KeptIds kept-ids-cross Covered
check_model KeptIds kept-ids-undone Agreement
check_model BucketRestore bucket-restore
check_model BucketRestore bucket-restore-none temporal=Back
check_model BucketRestore bucket-restore-undone Agreement

check_model RestoredHead head-whole temporal=CatchUp
check_model RestoredHead head-split temporal=CatchUp
check_model RestoredHead head-cross

check_model ReplayBoundary boundary-defer Stable
check_model ReplayBoundary boundary-block temporal=Terminates
check_model ReplayBoundary boundary-all Stable
check_model ReplayBoundary boundary-cached Stable
check_model ReplayBoundary boundary-volatile Stable
check_model ReplayBoundary boundary-saved
check_model ReplayBoundary boundary-downgrade temporal=Terminates
check_model ReplayBoundary boundary-upgrade

check_model WaitingRow wait-all Admitted
check_model WaitingRow wait-op temporal=EventuallyApplied
check_model WaitingRow wait-both
check_model WaitingRow wait-move

check_model StatusRetry retry-revive Retired
check_model StatusRetry retry-lower HeadKept
check_model StatusRetry retry-retired HeadKept
check_model StatusRetry retry-committed Retired
check_model StatusRetry retry-directory KeptAll
check_model StatusRetry retry-412
check_model StatusRetry retry-same
check_model StatusRetry retry-checked
check_model StatusRetry retry-union
check_model StatusRetry retry-replay
check_model StatusRetry retry-force-before
check_model StatusRetry retry-force-after StillLive

check_model BackfillRows rows-whole Exportable
check_model BackfillRows rows-head NoNewHistory
check_model BackfillRows rows-skip Reduced
check_model BackfillRows rows-stale NoStaleWait
check_model BackfillRows rows-one Reduced
check_model BackfillRows rows-cross
check_model BackfillRows rows-plain
check_model BackfillRows rows-wait
check_model BackfillRows rows-both
check_model BackfillRows rows-join
check_model BackfillRows rows-existing CoveredStored
check_model BackfillRows rows-missing
check_model BackfillRows rows-covered

check_model ActiveCut cut-head HeadCovered
check_model ActiveCut cut-record Recorded
check_model ActiveCut cut-loss Recoverable
check_model ActiveCut cut-freeze
check_model ActiveCut cut-early
check_model ActiveCut cut-extend

check_model CrossingScan scan-first Safe
check_model CrossingScan scan-last Safe
check_model CrossingScan scan-conflict
check_model CrossingScan scan-known
check_model CrossingScan scan-single
check_model CrossingScan scan-lost Safe
check_model CrossingScan scan-hold
check_model CrossingScan scan-pages Safe
check_model CrossingScan scan-forward
check_model CrossingScan scan-prior
check_model CrossingScan scan-atomic
check_model CrossingScan scan-twice

check_model FirstDirectory first-cas
check_model FirstDirectory first-overwrite Single
check_model FirstDirectory first-volatile CreatorOnly
check_model FirstDirectory first-member CreatorOnly
check_model FirstDirectory first-sole
check_model FirstDirectory first-expand temporal=Started
check_model FirstDirectory first-stamp
check_model FirstDirectory first-shared-stamp
check_model FirstDirectory first-clone CreatorOnly
check_model FirstDirectory first-distinct
check_model FirstDirectory first-absent Existing
check_model FirstDirectory first-retry
check_model FirstDirectory first-stray
check_model FirstDirectory first-loss Single
check_model FirstDirectory first-restore EmptyAtCreate
check_model FirstDirectory first-combined
check_model FirstDirectory first-body
check_model FirstDirectory first-changed temporal=Started
check_model FirstDirectory first-gated temporal=Started
check_model FirstDirectory first-due

check_model FirstDirectory first-body-retry
check_model FirstDirectory first-late
check_model FirstDirectory first-latest temporal=Started
check_model FirstDirectory first-stamp-late
check_model FirstDirectory first-stamp-join
check_model FirstDirectory first-stamp-copied CreatorOnly

check_model MissingStatus own-rush Covered
check_model MissingStatus own-full
check_model MissingStatus own-transit
check_model MissingStatus own-middle Covered
check_model MissingStatus own-limited
check_model MissingStatus own-switch
check_model MissingStatus own-later TailCovered
check_model MissingStatus own-tail
check_model MissingStatus own-raise NoOverwrite
check_model MissingStatus own-revive RivalRetired
check_model MissingStatus own-etag
check_model MissingStatus own-stop
check_model MissingStatus own-lower Historical
check_model MissingStatus own-confirm
check_model MissingStatus own-forget KnownFinal
check_model MissingStatus own-known
check_model MissingStatus own-unseen Historical
check_model MissingStatus own-wait temporal=Complete
check_model MissingStatus own-transient Historical
check_model MissingStatus own-stage
check_model MissingStatus own-resume
check_model MissingStatus own-retire-window RetirementKeepsHead
check_model MissingStatus own-repair-confirm

check_model ExportOrigin origin-local NoReturn
check_model ExportOrigin origin-update NoReturn
check_model ExportOrigin origin-staged NoReturn
check_model ExportOrigin origin-fresh
check_model ExportOrigin origin-uncapped NoReturn
check_model ExportOrigin origin-retained OnlyAnnounced
check_model ExportOrigin origin-shared OnlyAnnounced
check_model ExportOrigin origin-wait
check_model ExportOrigin origin-keep
check_model ExportOrigin origin-recover
check_model ExportOrigin origin-current Recovered
check_model ExportOrigin origin-present NoReturn
check_model ExportOrigin origin-gone Recovered
check_model ExportOrigin origin-evidence
check_model ExportOrigin origin-evidence-lost
check_model ExportOrigin origin-reply NoReturn
check_model ExportOrigin origin-cap EarlierHead
check_model ExportOrigin origin-safe

check_model ResumeHistory resume-none temporal=Completed
check_model ResumeHistory resume-later temporal=Completed
check_model ResumeHistory resume-infer Authorized
check_model ResumeHistory resume-segments temporal=Completed
check_model ResumeHistory resume-discard Kept
check_model ResumeHistory resume-sent temporal=Completed
check_model ResumeHistory resume-latest OwnBound
check_model ResumeHistory resume-switch
check_model ResumeHistory resume-union
check_model ResumeHistory resume-idle
check_model ResumeHistory resume-guess
check_model ResumeHistory resume-absent temporal=Completed
check_model ResumeHistory resume-full
check_model ResumeHistory resume-known temporal=Completed

check_model ResumeHistory resume-nocut OwnBound
check_model ResumeHistory resume-local
check_model ResumeHistory resume-prune Kept
check_model ResumeHistory resume-cached
check_model ResumeHistory resume-rolled Authorized
check_model ResumeHistory resume-passive
check_model ResumeHistory resume-above

check_model ForeignCreate foreign-race NoStop
check_model ForeignCreate foreign-bytes NoStranded
check_model ForeignCreate foreign-early NoStop
check_model ForeignCreate foreign-revive Preserved
check_model ForeignCreate foreign-valid
check_model ForeignCreate foreign-original
check_model ForeignCreate foreign-copy
check_model ForeignCreate foreign-claim
check_model ForeignCreate foreign-orphan NoClaimBeforeCommit
check_model ForeignCreate foreign-restore
check_model ForeignCreate foreign-live RestoresLive
check_model ForeignCreate foreign-retired RestoresRetired

check_model GroupScan group-complete
check_model GroupScan group-dynamic
check_model GroupScan group-earlier Safe
check_model GroupScan group-naive Safe
check_model GroupScan group-oversized-unsafe Safe
check_model GroupScan group-stall-progress temporal=Completes
check_model GroupScan group-stall-safe
check_model GroupScan group-transient-progress temporal=Completes
check_model GroupScan group-transient-safe
check_model GroupScan group-guard
check_model BranchUnion branch-split NoSplit
check_model BranchUnion branch-crash NoSilentSplit
check_model BranchUnion branch-quiet QuietLocal
check_model BranchUnion branch-hidden NoHidden
check_model BranchUnion branch-reply NoRepeat
check_model BranchUnion branch-recorded NoLow
check_model BranchUnion branch-raise NoRaise
check_model BranchUnion branch-resume NoLate
check_model BranchUnion branch-blocked temporal=CatchUp
check_model BranchUnion branch-stop temporal=CatchUp
check_model BranchUnion branch-match NoSuccess
check_model BranchUnion branch-agree
check_model BranchUnion branch-repairing
check_model BranchUnion branch-progress
check_model BranchUnion branch-safety
check_model BlockedMerge blocked-own temporal=Rejoined
check_model BlockedMerge blocked-foreign temporal=Rejoined
check_model BlockedMerge blocked-invalid temporal=Rejoined
check_model BlockedMerge blocked-clash temporal=Rejoined
check_model BlockedMerge blocked-own-head temporal=Fresh
check_model BlockedMerge blocked-unknown-head temporal=Rejoined
check_model BlockedMerge blocked-invalid-park temporal=Fresh
check_model BlockedMerge blocked-foreign-head
check_model BlockedMerge blocked-foreign-job temporal=Settled
check_model BlockedMerge blocked-text BRemoves
check_model BlockedMerge blocked-removed CRemoves
check_model BlockedMerge blocked-late Once
check_model BlockedMerge blocked-number Honest
check_model BlockedMerge blocked-match
check_model BlockedMerge blocked-blind Honest
check_model BlockedMerge blocked-replace
check_model BlockedMerge blocked-park
check_model BlockedMerge blocked-park-job temporal=Settled
check_model BlockedMerge blocked-fix
check_model ExportMerge export-text Edits
check_model ExportMerge export-late Edits
check_model ExportMerge export-blobs Data
check_model ExportMerge export-stuck temporal=Finishes
check_model ExportMerge export-fix
check_model BlobFence blob-stated Bytes
check_model BlobFence blob-own
check_model BlobFence blob-own-holds Bytes
check_model BlobFence blob-keep
check_model BlobFence blob-keep-holds
check_model BlobFence blob-gone NeverGone
check_model BlobFence blob-retired Bytes
check_model HeadScan headscan-once NotFooled
check_model HeadScan headscan-listing NotFooled
check_model HeadScan headscan-relist
check_model HeadScan headscan-keep
check_model HeadScan headscan-fallen NotFooled
check_model HeadScan headscan-late NoLate
check_model HeadScan headscan-cross
check_model HeadScan headscan-cross-fallen
check_model HeadScan headscan-falls NotFooled
check_model HeadScan headscan-cross-falls
check_model HeadScan headscan-cross-stop NoNeedlessStop

check_model LocalHandoff handoff-match
check_model LocalHandoff handoff-fence
check_model LocalHandoff handoff-backup NoByteConflict
check_model LocalHandoff handoff-same-bytes NoByteConflict
check_model LocalHandoff handoff-same-readers ReadersAgree
check_model LocalHandoff handoff-third-readers ReadersAgree
check_model LocalHandoff handoff-retire-put NoPostRetireConflict
check_model LocalHandoff handoff-digest-bytes NoByteConflict
check_model LocalHandoff handoff-digest-readers
check_model LocalHandoff handoff-digest-local LocalMatchesRemote

check_model SnapshotPhase phase-text-copy NoFalseCopy
check_model SnapshotPhase phase-text-quiet
check_model SnapshotPhase phase-text-own OwnAvailable
check_model SnapshotPhase phase-text-stuck temporal=Settles
check_model SnapshotPhase phase-text-received ReceivedAvailable
check_model SnapshotPhase phase-durable-received ReceivedAvailable
check_model SnapshotPhase phase-retain-rollback NoRollback
check_model SnapshotPhase phase-retain-lower NoFinishedRollback
check_model SnapshotPhase phase-retain-fallback
check_model SnapshotPhase phase-both-stuck temporal=Settles
check_model SnapshotPhase phase-hold-first
check_model SnapshotPhase phase-hold-wait
check_model SnapshotPhase phase-hold-full
check_model SnapshotPhase phase-hold-lower
check_model SnapshotPhase phase-hold-dropped temporal=Settles

check_model HistoryScope scope-union-loss NoForeignRepair
check_model HistoryScope scope-union-rollback NoExcessHead
check_model HistoryScope scope-union-cleared
check_model HistoryScope scope-switch-loss NoForeignRepair
check_model HistoryScope scope-switch-cleared
check_model HistoryScope scope-backfill-loss NoForeignRepair
check_model HistoryScope scope-hole-max NoForeignRepair
check_model HistoryScope scope-hole-prefix temporal=Completed
check_model HistoryScope scope-hole-scan
check_model HistoryScope scope-hole-freeze

check_model RetiredMerge merge-text NoResurrection
check_model RetiredMerge merge-head
check_model RetiredMerge merge-head-raised NoDuplicate
check_model RetiredMerge merge-head-lost temporal=AllVisible
check_model RetiredMerge merge-head-stay temporal=UnionFinishes
check_model RetiredMerge merge-finish
check_model RetiredMerge merge-finish-stay
check_model RetiredMerge merge-finish-unsaved NoDuplicate

if [[ $checked == 0 ]]; then
  echo "No TLC checks match MODEL=${MODEL:-} CASE=${CASE:-}" >&2
  exit 1
fi
for file in *.cfg *.tla; do
  if [[ ! -f $work/$file ]]; then
    echo "Missing TLC check for $file" >&2
    exit 1
  fi
done
echo "$checked TLC checks matched their expected results."
