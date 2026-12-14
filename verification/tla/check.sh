#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
check_model() {
  local model=$1 policy=$2 expected=${3:-}
  local status=0
  java -Xmx256m -XX:+UseParallelGC -cp "${TLA2TOOLS:?Set TLA2TOOLS to tla2tools.jar}" \
    tlc2.TLC -workers 1 -deadlock -metadir "$work/$policy" \
    -config "$policy.cfg" "$model.tla" > "$work/log" 2>&1 || status=$?
  cat "$work/log"
  if [[ -n $expected ]]; then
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
