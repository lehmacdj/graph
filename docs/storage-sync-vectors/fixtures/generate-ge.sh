#!/usr/bin/env bash
# Generates the fixtures that ge writes (ge/ next to this script), which
# GraphKit's tests open (Nodal/GraphKit/Tests/GraphSyncTests/
# GeFixtureTests.swift). See README.md.
#
#   ./generate-ge.sh
#
# It builds ge with stack unless $GE names a built one (concurrent stack
# builds deadlock: run it under the lock that other builds take, or give it
# $GE), and graph-syncd with xcodebuild unless $GRAPH_SYNCD names the
# executable in a built graph-syncd.app (into $GRAPH_SYNC_E2E_DERIVED_DATA,
# which scripts/sync-e2e.sh uses too). Graphs become synced as users make
# them so, with `ge sync add`, which runs graph-syncd; its configuration is a
# file in the working directory, and no service runs. It runs outside the
# Claude Code sandbox (flock, Darwin notifications). Everything it writes is in a new directory under $TMPDIR,
# which it prints; the fixtures it replaces are kept there too.
#
# ge can't upload, receive or pin: where a fixture needs what the sync engine
# or the app would have done, the script does it with sqlite3, as the CLI's
# own tests do, and says so.

set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/../../.." && pwd)
# shellcheck source=common.sh
source "$here/common.sh"

work=$(mktemp -d "${TMPDIR:-/tmp}/ge-fixtures.XXXXXX")
echo "working in $work"
export XDG_DATA_HOME="$work/xdg"
unset VISUAL EDITOR

if [[ -z ${GE:-} ]]; then
  (cd "$repo/cli" && stack build graph:exe:ge >"$work/stack-build.log" 2>&1) ||
    { tail -n 30 "$work/stack-build.log" >&2; exit 1; }
  GE="$(cd "$repo/cli" && stack path --local-install-root)/bin/ge"
fi
if [[ -z ${GRAPH_SYNCD:-} ]]; then
  derived=${GRAPH_SYNC_E2E_DERIVED_DATA:-${TMPDIR:-/tmp}/graph-sync-e2e-derived-data}
  lockf "$derived.lock" xcodebuild -project "$repo/Nodal/Nodal.xcodeproj" \
    -scheme graph-syncd -destination 'platform=macOS' \
    -derivedDataPath "$derived" CODE_SIGNING_ALLOWED=NO build \
    >"$work/xcodebuild.log" 2>&1 ||
    { tail -n 30 "$work/xcodebuild.log" >&2; exit 1; }
  GRAPH_SYNCD="$derived/Build/Products/Debug/graph-syncd.app/Contents/MacOS/graph-syncd"
fi
# what `ge sync` runs
export GRAPH_SYNCD

graphs="$work/graphs"
mkdir -p "$graphs" "$work/evicted" "$work/out/ge"
cd "$graphs"

ge() { "$GE" "$@" </dev/null >>"$work/ge.log" 2>&1; }

# Switches the local graph in $1 to synced, as `ge sync add` does for users:
# graph-syncd writes the seed operations and a configuration entry with a
# `file:` remote that nothing uploads to
ge_sync_add() {
  ge sync add "$1" --endpoint "file://$work/remote" --bucket bucket \
    --prefix graphs --config "$work/graph-syncd.json" --no-launchctl \
    --credentials-file "$work/credentials.json"
}

sql() { sqlite3 -cmd '.timeout 5000' "$1/graph.sqlite3" "$2"; }

# The hash (lowercase hex) of the data of the node that the edge from the
# origin with this label leads to
data_hash() {
  sql "$1" "SELECT lower(hex(d.hash)) FROM edge e JOIN data d ON d.n = e.o
    WHERE e.s = '000000000000' AND e.l = '$2'"
}

now_ms() { echo $(($(date +%s) * 1000)); }

# An editor for `vi` that replaces the data with its argument
make_editor() {
  printf '#!/bin/sh\nprintf %%s %q > "$1"\n' "$2" >"$work/$1"
  chmod +x "$work/$1"
}

# ---------------------------------------------------------------- local

# A local graph: edges, data, a removed edge (a tombstone), and two labels
# that are canonically equivalent but different (café, NFC and NFD)
ge --new --sqlite local -e 'mk a/b'
ge local -e 'text note hello from ge'
ge local -e $'mk "caf\xc3\xa9"'
ge local -e $'mk "cafe\xcc\x81"'
ge local -e 'mk gone'
ge local -e 'rm gone'

# ---------------------------------------------------------------- synced

# A synced graph whose operations are all waiting to be uploaded: the
# switch's seed operation (written by graph-syncd), edges, data set and set
# again, a removed edge, and a node deleted with its data (a set-data action
# with null)
ge --new --sqlite synced -e 'mk a/b'
ge_sync_add synced
ge synced -e 'text note hello from ge'
make_editor changed "changed by ge"
VISUAL="$work/changed" ge synced -e 'cd note; vi'
ge synced -e $'mk "caf\xc3\xa9"'
ge synced -e $'mk "cafe\xcc\x81"'
ge synced -e 'rm a/b'
ge synced -e 'text gone deleted by ge'
ge synced -e 'rmnf gone'

# ---------------------------------------------------------------- uploaded

# A synced graph whose first operations the engine uploaded: it keeps the
# row of the last of them as one that it decoded only in part (as it would
# with an action kind that a later version knows), to apply it again after
# an upgrade. The operations after them remove a tag of an uploaded one and
# tags of their own, and set data. This is the original whose copy
# new-identity/ is.
ge --new --sqlite uploaded -e 'mk a/b'
ge_sync_add uploaded
ge uploaded -e 'text note hello from ge'
ge uploaded -e 'mk c'
# what the engine records once it uploaded them: uploaded_seq and cut_seq,
# their rows deleted from op but the last one's, kept as decoded in part
uploaded_seq=$(sql uploaded "SELECT value - 1 FROM meta WHERE key = 'next_seq'")
sql uploaded "
  INSERT INTO sync_state (key, value) VALUES ('uploaded_seq', $uploaded_seq);
  INSERT INTO sync_state (key, value) VALUES ('cut_seq', $uploaded_seq);
  DELETE FROM op WHERE seq < $uploaded_seq;
  UPDATE op SET fully_decoded = 0 WHERE seq = $uploaded_seq;"
ge uploaded -e 'rm a/b'
ge uploaded -e 'mk d/e'
ge uploaded -e 'rm d/e'
VISUAL="$work/changed" ge uploaded -e 'cd note; vi'

# ---------------------------------------------------------------- new-identity

# A copy of uploaded/ after ge took a new identity in it: `mk c` changes
# nothing, but its transaction may write, so ge compares the copy marker
# first (the copy's file has another inode) and renumbers the operations
# that were not uploaded under a fresh device id
cp -R uploaded new-identity
ge new-identity -e 'mk c'
[[ "$(sql uploaded "SELECT hex(value) FROM meta WHERE key = 'device_id'")" != \
  "$(sql new-identity "SELECT hex(value) FROM meta WHERE key = 'device_id'")" ]] ||
  { echo "ge took no new identity in new-identity/" >&2; exit 1; }

# ---------------------------------------------------------------- wants

# A synced graph whose blob_want rows carry each reason: the app keeps every
# blob downloaded (meta.pin_all, bit 2 for the data there then) and pinned
# one singly (bit 1), which the script does as GraphKit's setPinAll and
# want(pinned:) do; then ge reads data whose blob isn't on the device (the
# script moves the files away, as if they were evicted), which it wants
# (bit 4) from a stand-in engine that stops, or records an error, before
# it downloads anything
ge --new --sqlite wants -e 'text pinned pinned by the app'
ge_sync_add wants
ge wants -e 'text ruled pinned by the rule'
ge wants -e 'text kept kept downloaded'
sql wants "
  INSERT OR REPLACE INTO meta (key, value) VALUES ('pin_all', 1);
  INSERT INTO blob_want (hash, wanted_at, pinned, present_at, error, attempts)
    SELECT DISTINCT hash, $(now_ms), 2, NULL, NULL, 0 FROM data
    WHERE hash IS NOT NULL
    ON CONFLICT (hash) DO UPDATE SET pinned = pinned | 2;
  INSERT INTO blob_want (hash, wanted_at, pinned, present_at, error, attempts)
    VALUES (X'$(data_hash wants pinned)', $(now_ms), 1, NULL, NULL, 0)
    ON CONFLICT (hash) DO UPDATE SET wanted_at = excluded.wanted_at,
      pinned = pinned | 1, error = NULL, attempts = 0;"
ge wants -e 'text asked asked for by ge'

for label in pinned ruled asked; do
  h=$(data_hash wants "$label")
  mkdir -p "$work/evicted/$label"
  mv "wants/blobs/${h:0:2}/$h" "$work/evicted/$label/"
done

# A stand-in for the sync engine of the graph $1, run while it holds the
# engine lock: once a client wants the blob $2, it records the error $3 on
# the want (if one is given) and announces the change, and exits, which lets
# the lock go
stand_in_engine() {
  local g=$1 h=$2 error=$3
  touch "$g.engine-ready"
  until [[ "$(sqlite3 -cmd '.timeout 5000' "$g/graph.sqlite3" \
    "SELECT pinned & 4 FROM blob_want WHERE hash = X'$h'")" == 4 ]]; do
    sleep 0.05
  done
  if [[ -n $error ]]; then
    sqlite3 -cmd '.timeout 5000' "$g/graph.sqlite3" "UPDATE blob_want
      SET error = '$error', attempts = attempts + 1 WHERE hash = X'$h'"
    notifyutil -p io.github.lehmacdj.graph.changed
  fi
}
export -f stand_in_engine

# Reads the data under the label with ge while the stand-in engine runs:
# ge wants the blob and fails at once (blob-download-failed) when the error
# given is recorded, or after the hand-over time (sync-service-stopped)
# when the engine stops without one
read_while_engine_stops() {
  local label=$1 error=${2:-} engine
  lockf -k wants/sync.lock bash -c 'set -euo pipefail; stand_in_engine "$@"' \
    engine "$graphs/wants" "$(data_hash wants "$label")" "$error" &
  engine=$!
  until [[ -e wants.engine-ready ]]; do sleep 0.05; done
  mv wants.engine-ready "$work/evicted/engine-ready-$label"
  if VISUAL=cat ge wants -e "cd $label; vi"; then
    echo "ge read $label, whose blob isn't there" >&2
    exit 1
  fi
  wait "$engine"
}

read_while_engine_stops pinned
read_while_engine_stops ruled \
  "the object storage has no such blob (http 404)"
read_while_engine_stops asked
# a blob that is there: ge reads it without wanting it
VISUAL=cat ge wants -e 'cd kept; vi'
grep -q 'kept downloaded' "$work/ge.log"

expected_wants="kept|2|0|
pinned|7|0|
ruled|6|1|the object storage has no such blob (http 404)
asked|4|0|"
wants_now=$(for label in kept pinned ruled asked; do
  printf '%s|' "$label"
  sql wants "SELECT pinned, attempts, coalesce(error, '') FROM blob_want
    WHERE hash = X'$(data_hash wants "$label")'"
done)
[[ $wants_now == "$expected_wants" ]] ||
  { printf 'unexpected wants:\n%s\n' "$wants_now" >&2; exit 1; }

# ---------------------------------------------------------------- output

for g in local synced uploaded new-identity wants; do
  compact_graph "$graphs/$g" "$work/out/ge/$g"
done
replace_dir "$work/out/ge" "$here/ge" "$work/previous-ge"
echo "wrote $here/ge (the previous fixtures are in $work/previous-ge)"
