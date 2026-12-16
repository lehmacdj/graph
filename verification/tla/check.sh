#!/usr/bin/env bash
set -euo pipefail

: "${TLA2TOOLS:?Set TLA2TOOLS to the path of tla2tools.jar}"
if [[ $TLA2TOOLS != /* ]]; then
  TLA2TOOLS=$PWD/$TLA2TOOLS
fi
cd "$(dirname "$0")"
work=$(mktemp -d)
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

check_model SegmentRank rank-key HistorySurvives
check_model SegmentRank rank-target HistorySurvives
check_model SegmentRank rank-ordered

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

check_model KeyPlans keys-literal Acyclic
check_model KeyPlans keys-exclude HasCurrent
check_model KeyPlans keys-older Acyclic
check_model KeyPlans keys-lost Acyclic
check_model KeyPlans keys-forget Acyclic
check_model KeyPlans keys-largest LargestSurvives
check_model KeyPlans keys-both
check_model KeyPlans keys-mixed HasCurrent
check_model KeyPlans keys-mixed-both
check_model KeyPlans keys-late LargestSurvives
check_model KeyPlans keys-rotations

check_model KeyRollback rollback-notice NoReturn
check_model KeyRollback rollback-record NoReturn
check_model KeyRollback rollback-items NoReturn
check_model KeyRollback rollback-orphan temporal=Progress
check_model KeyRollback rollback-volatile NoReturn
check_model KeyRollback rollback-last temporal=Progress
check_model KeyRollback rollback-unlinked temporal=Progress
check_model KeyRollback rollback-restart
check_model KeyRollback rollback-missing
check_model KeyRollback rollback-intact
check_model KeyRollback rollback-resume
check_model KeyRollback rollback-ignore

check_model KeyVisibility visible-old OldArrived
check_model KeyVisibility visible-new NewArrived
check_model KeyVisibility visible-absent FullyDelivered
check_model KeyVisibility visible-all
check_model KeyVisibility visible-held Warned
check_model KeyVisibility visible-readable

check_model UploadCut upload-steady
check_model UploadCut upload-strict temporal=Announced
check_model UploadCut upload-restart temporal=Announced
check_model UploadCut upload-pin Current
check_model UploadCut upload-current
check_model UploadCut upload-resume
check_model UploadCut upload-sibling Readable
check_model UploadCut upload-repeat
check_model UploadCut upload-repeat-both
check_model UploadCut upload-selective
check_model UploadCut upload-selective-both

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
