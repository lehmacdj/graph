#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
for policy in current retain; do
  status=0
  java -Xmx256m -XX:+UseParallelGC -cp "${TLA2TOOLS:?Set TLA2TOOLS to tla2tools.jar}" \
    tlc2.TLC -workers 1 -deadlock -metadir "$work/$policy" \
    -config "$policy.cfg" SnapshotRecovery.tla > "$work/log" 2>&1 || status=$?
  cat "$work/log"
  if [[ $policy == current ]]; then
    [[ $status == 12 ]]
    grep -q 'Invariant HistoryAvailable is violated' "$work/log"
  else
    [[ $status == 0 ]]
    grep -q 'Model checking completed. No error has been found' "$work/log"
  fi
done
