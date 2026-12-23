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

check_model BlobFence blob-stated Bytes
check_model BlobFence blob-own
check_model BlobFence blob-own-holds Bytes
check_model BlobFence blob-keep
check_model BlobFence blob-keep-holds
check_model BlobFence blob-gone NeverGone
check_model BlobFence blob-retired Bytes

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
