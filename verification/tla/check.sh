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

if [[ $matched == 0 ]]; then
  echo "No TLC checks for model $MODEL" >&2
  exit 1
fi
