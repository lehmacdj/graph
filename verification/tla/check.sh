#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

matched=0
check_model() {
  local model=$1 policy=$2 expected=${3:-}
  [[ -z ${MODEL:-} || $MODEL == "$model" ]] || return 0
  matched=1
  local status=0
  echo "Checking $model ($policy)"
  java -Xmx256m -XX:+UseParallelGC -cp "${TLA2TOOLS:?Set TLA2TOOLS to tla2tools.jar}" \
    tlc2.TLC -workers 1 -deadlock -metadir "$work/$policy" \
    -config "$policy.cfg" "$model.tla" > "$work/log" 2>&1 || status=$?
  cat "$work/log"
  if [[ $expected == temporal ]]; then
    [[ $status == 13 ]]
    grep -q 'Temporal properties were violated' "$work/log"
  elif [[ -n $expected ]]; then
    [[ $status == 12 ]]
    grep -q "Invariant $expected is violated" "$work/log"
  else
    [[ $status == 0 ]]
    grep -q 'Model checking completed. No error has been found' "$work/log"
  fi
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
check_model InheritedPrefix absent temporal
check_model InheritedPrefix reused Agreement
check_model InheritedPrefix inherit

check_model SegmentRank rank-key HistorySurvives
check_model SegmentRank rank-target HistorySurvives
check_model SegmentRank rank-ordered

check_model RestoredHead head-whole temporal
check_model RestoredHead head-split temporal
check_model RestoredHead head-cross

check_model ReplayBoundary boundary-defer Stable
check_model ReplayBoundary boundary-block temporal
check_model ReplayBoundary boundary-all Stable
check_model ReplayBoundary boundary-cached Stable
check_model ReplayBoundary boundary-volatile Stable
check_model ReplayBoundary boundary-saved
check_model ReplayBoundary boundary-downgrade temporal
check_model ReplayBoundary boundary-upgrade

check_model WaitingRow wait-all Admitted
check_model WaitingRow wait-op temporal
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
check_model KeyRollback rollback-orphan temporal
check_model KeyRollback rollback-volatile NoReturn
check_model KeyRollback rollback-last temporal
check_model KeyRollback rollback-unlinked temporal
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

if [[ $matched == 0 ]]; then
  echo "No TLC checks for model $MODEL" >&2
  exit 1
fi
