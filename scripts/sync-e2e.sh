#!/usr/bin/env bash
# End-to-end test of the two implementations of SQLite graphs and their sync
# (docs/storage-sync.md): the Haskell CLI `ge` writes graphs, the macOS sync
# service `graph-syncd` (GraphKit) syncs them, as two devices (two graph
# directories, two services) sharing one `file:` bucket. Every setup step goes
# through `ge sync`, which runs $GRAPH_SYNCD, with each device's configuration
# in its own file (`--config`); the services are started directly, never as
# launch agents.
#
#   scripts/sync-e2e.sh            run the scenarios
#   scripts/sync-e2e.sh --large N [--label-bytes B]
#                                  also time importing, switching to synced
#                                  (ge sync add) and first syncing a graph of
#                                  about N edges (labels padded to B bytes,
#                                  to make its seed operations large)
#
# Each run of `ge` may take $GRAPH_SYNC_E2E_GE_SECONDS seconds (by default 60,
# and with --large one more for each 1000 edges).
#
# It builds `ge` with stack and `graph-syncd` with xcodebuild (into its own
# derived data, $GRAPH_SYNC_E2E_DERIVED_DATA, by default under $TMPDIR, which
# runs share: a lock on <derived data>.lock keeps two from building into it
# at once), unless $GE and $GRAPH_SYNCD name built executables ($GRAPH_SYNCD
# the executable inside graph-syncd.app). Concurrent
# runs must not build `ge` at once either (stack deadlocks): run them under
# one lock, or give them $GE. It needs to run outside
# the Claude Code sandbox (stack, xcodebuild, flock, Darwin notifications).
# Everything it writes is in a new directory under $TMPDIR, which it prints
# and leaves for inspection; it never touches the real graph-syncd
# configuration or Keychain (`file:` endpoints need no credentials) and only
# signals processes it started.

set -euo pipefail

repo=$(cd "$(dirname "$0")/.." && pwd)
large_edges=""
label_bytes=0
while (($#)); do
  case "$1" in
    --large) large_edges=$2; shift 2 ;;
    --label-bytes) label_bytes=$2; shift 2 ;;
    *) echo "usage: $0 [--large <edges> [--label-bytes <bytes>]]" >&2; exit 2 ;;
  esac
done

ge_seconds=${GRAPH_SYNC_E2E_GE_SECONDS:-$((60 + ${large_edges:-0} / 1000))}

work=$(mktemp -d "${TMPDIR:-/tmp}/graph-sync-e2e.XXXXXX")
echo "working in $work"
export XDG_DATA_HOME="$work/xdg"
export GRAPH_SYNCD_DISCOVERY_SECONDS=0.5
unset GRAPH_SYNCD_CONFIG
# `vi` runs $VISUAL; the scenarios set it per command
unset VISUAL EDITOR

# ---------------------------------------------------------------- processes

children=()

stop_pid() {
  local pid=$1 i
  kill -TERM "$pid" 2>/dev/null || return 0
  for ((i = 0; i < 150; i++)); do
    kill -0 "$pid" 2>/dev/null || { wait "$pid" 2>/dev/null || true; return 0; }
    sleep 0.1
  done
  kill -KILL "$pid" 2>/dev/null || true
  wait "$pid" 2>/dev/null || true
}

cleanup() {
  local status=$? pid
  for pid in "${children[@]+"${children[@]}"}"; do stop_pid "$pid"; done
  if ((status != 0)); then
    echo "FAILED; logs and graphs are in $work" >&2
    for log in "$work"/logs/*.log; do
      [[ -s $log ]] || continue
      echo "--- $log" >&2
      tail -n 20 "$log" >&2
    done
  fi
}
trap cleanup EXIT
trap 'exit 130' INT TERM

fail() {
  echo "FAIL: $*" >&2
  exit 1
}

step() { echo "== $*"; }

# Runs a command, failing (124) if it takes more than the given seconds.
with_timeout() {
  local seconds=$1 pid status
  shift
  "$@" &
  pid=$!
  children+=("$pid")
  local deadline=$((SECONDS + seconds))
  while kill -0 "$pid" 2>/dev/null; do
    if ((SECONDS >= deadline)); then
      stop_pid "$pid"
      return 124
    fi
    sleep 0.05
  done
  status=0
  wait "$pid" || status=$?
  return "$status"
}

# Waits until a command succeeds, checking every 0.2 s, for at most the given
# seconds.
eventually() {
  local seconds=$1 description=$2
  shift 2
  local deadline=$((SECONDS + seconds))
  until "$@" >/dev/null 2>&1; do
    ((SECONDS < deadline)) || fail "not within ${seconds}s: $description"
    sleep 0.2
  done
}

# ------------------------------------------------------------------- builds

if [[ -z ${GE:-} ]]; then
  step "building ge"
  (cd "$repo/cli" && stack build graph:exe:ge >"$work/stack-build.log" 2>&1) ||
    { tail -n 30 "$work/stack-build.log" >&2; fail "stack build"; }
  GE="$(cd "$repo/cli" && stack path --local-install-root)/bin/ge"
fi
if [[ -z ${GRAPH_SYNCD:-} ]]; then
  step "building graph-syncd"
  derived=${GRAPH_SYNC_E2E_DERIVED_DATA:-${TMPDIR:-/tmp}/graph-sync-e2e-derived-data}
  lockf "$derived.lock" xcodebuild -project "$repo/Nodal/Nodal.xcodeproj" -scheme graph-syncd \
    -destination 'platform=macOS' -derivedDataPath "$derived" \
    CODE_SIGNING_ALLOWED=NO build >"$work/xcodebuild.log" 2>&1 ||
    { tail -n 30 "$work/xcodebuild.log" >&2; fail "xcodebuild"; }
  GRAPH_SYNCD="$derived/Build/Products/Debug/graph-syncd.app/Contents/MacOS/graph-syncd"
fi
# what `ge sync` runs
export GRAPH_SYNCD
[[ -x $GE ]] || fail "ge is not at $GE"
[[ -x $GRAPH_SYNCD ]] || fail "graph-syncd is not at $GRAPH_SYNCD"
# GHC links with -undefined dynamic_lookup: a C function that a package calls
# but doesn't compile is a call to NULL at run time (blake3's NEON code was)
unresolved=$(nm -m "$GE" | grep 'dynamically looked up' || true)
[[ -z $unresolved ]] || fail "ge has symbols that nothing defines: $unresolved"

mkdir -p "$work/logs" "$work/a" "$work/b" "$work/c"
remote="file://$work/remote"
cd "$work"

# ------------------------------------------------------------------ helpers

# ge on a graph of a device: `on a ge <dir> <args...>` runs in the device's
# directory
ge_on() {
  local device=$1
  shift
  (cd "$work/$device" && with_timeout "$ge_seconds" "$GE" "$@" </dev/null)
}

# `ge sync <command>` with the configuration of a device:
# `ge_sync a add <dir> ...`
ge_sync() {
  local device=$1
  shift
  with_timeout "$ge_seconds" "$GE" sync "$@" \
    --config "$work/$device/config.json" --no-launchctl \
    --credentials-file "$work/$device/credentials.json" </dev/null
}

# The service of a device, whose pid is in $daemon_<device>
start_daemon() {
  local device=$1
  "$GRAPH_SYNCD" --config "$work/$device/config.json" \
    --credentials-file "$work/$device/credentials.json" run \
    >>"$work/logs/syncd-$device.log" 2>&1 </dev/null &
  printf -v "daemon_$device" %s "$!"
  children+=("$!")
}

stop_daemon() {
  local var="daemon_$1"
  [[ -n ${!var:-} ]] || return 0
  stop_pid "${!var}"
  printf -v "$var" %s ""
}

# Every row of the replicated state of a graph, in a canonical order: the
# live tags of edges and nodes, the tombstones, the data registers (with the
# timestamp of their winner) and the version vector. Two devices that applied
# the same operations print the same; the triples, nodes and data values
# follow from these rows.
dump() {
  sqlite3 -cmd '.timeout 5000' "$1/graph.sqlite3" <<'SQL'
SELECT 'edge', hex(device), seq, idx, s, l, o FROM edge ORDER BY device, seq, idx;
SELECT 'node', hex(device), seq, idx, n FROM node ORDER BY device, seq, idx;
SELECT 'tombstone', hex(device), seq, idx FROM tombstone ORDER BY device, seq, idx;
SELECT 'data', n, hex(hash), size, hlc_wall, hlc_counter, hex(device), idx
  FROM data ORDER BY n;
SELECT 'version', hex(device), seq FROM version_vector ORDER BY device;
SQL
}

# The graph as a user sees it: triples, existing nodes, data values
facts() {
  sqlite3 -cmd '.timeout 5000' "$1/graph.sqlite3" <<'SQL'
SELECT 'edge', s, l, o FROM (SELECT DISTINCT s, l, o FROM edge) ORDER BY s, l, o;
SELECT 'node', n FROM (
  SELECT '000000000000' AS n UNION SELECT n FROM node UNION SELECT s FROM edge
  UNION SELECT o FROM edge UNION SELECT n FROM data WHERE hash IS NOT NULL
) ORDER BY n;
SELECT 'data', n, hex(hash) FROM data WHERE hash IS NOT NULL ORDER BY n;
SQL
}

# Whether the graphs in the given directories have the same state, and have
# uploaded all of their own operations
converged() {
  local first=$1 dir
  shift
  pending "$first" && return 1
  for dir in "$@"; do
    pending "$dir" && return 1
    [[ "$(dump "$first")" == "$(dump "$dir")" ]] || return 1
  done
}

# Whether the graph has own operations that are not uploaded
pending() {
  local n
  n=$(sqlite3 -cmd '.timeout 5000' "$1/graph.sqlite3" "
    SELECT (SELECT value FROM meta WHERE key = 'next_seq') - 1
      - coalesce((SELECT value FROM sync_state WHERE key = 'uploaded_seq'), 0)")
  ((n > 0))
}

uploaded() { ! pending "$1"; }

wait_converged() {
  local description=$1
  shift
  local deadline=$((SECONDS + 40))
  until converged "$@"; do
    if ((SECONDS >= deadline)); then
      local dir
      for dir in "$@"; do dump "$dir" >"$work/logs/dump-$(basename "$dir").txt"; done
      fail "not converged within 40s: $description (dumps in $work/logs)"
    fi
    sleep 0.2
  done
}

meta() { sqlite3 -cmd '.timeout 5000' "$1/graph.sqlite3" "SELECT $2 FROM meta WHERE key = '$3'"; }

has_fact() { facts "$1" | grep -cxF "$2" >/dev/null; }

# An editor for `vi` that replaces the data with its argument
make_editor() {
  local name=$1 content=$2
  printf '#!/bin/sh\nprintf %%s %q > "$1"\n' "$content" >"$work/$name"
  chmod +x "$work/$name"
}

# An editor for `vi` that replaces the data with the file's content
copying_in() {
  printf '#!/bin/sh\ncat %q > "$1"\n' "$2" >"$work/$1"
  chmod +x "$work/$1"
}

# An editor for `vi` that copies the data to the file
copying_out() {
  printf '#!/bin/sh\ncat "$1" > %q\n' "$2" >"$work/$1"
  chmod +x "$work/$1"
}

device_id() { meta "$1" "hex(value)" device_id; }

# The want of a blob (given as lowercase hex): its pinned bits, and whether
# the engine recorded the blob present, as `pinned|present`; nothing without
# a want
want_of() {
  sqlite3 -cmd '.timeout 5000' "$1/graph.sqlite3" \
    "SELECT pinned || '|' || (present_at IS NOT NULL) FROM blob_want WHERE hash = X'$2'"
}

want_is() { [[ "$(want_of "$1" "$2")" == "$3" ]]; }

# Pauses the service of a device (it keeps the engine lock, so that it
# still counts as running), not in the middle of a write to the graph
pause_daemon() {
  local var="daemon_$1" dir=$2 i
  for ((i = 0; i < 50; i++)); do
    kill -STOP "${!var}"
    sqlite3 -cmd '.timeout 0' "$dir/graph.sqlite3" "BEGIN IMMEDIATE; ROLLBACK" \
      >/dev/null 2>&1 && return 0
    kill -CONT "${!var}"
    sleep 0.1
  done
  fail "the service of $1 kept writing the graph"
}

# Whether the graph's device id is not the given one (for `eventually`,
# which runs it again each time)
device_id_is_not() { [[ "$(device_id "$2")" != "$1" ]]; }

# ---------------------------------------------------------------- scenarios

a="$work/a/g1"
b="$work/b/g1"

step "device A: import simple.g, switch it with ge sync add"
ge_on a g1 --import-node-files "$repo/examples/simple.g" -e ls >"$work/logs/import.log"
[[ "$(meta "$a" value mode)" == local ]] || fail "an imported graph is local"
# as a database written before blob_want was part of the schema
sqlite3 "$a/graph.sqlite3" "DROP TABLE IF EXISTS blob_want"
ge_sync a add "$a" --endpoint "$remote" --bucket bucket --prefix graphs \
  >>"$work/logs/ge-sync.log" 2>&1 || fail "ge sync add of a local graph"
[[ "$(meta "$a" value mode)" == synced ]] || fail "ge sync add switched A to synced"
graph1=$(meta "$a" "lower(hex(value))" graph_id)

step "device A: a second graph created with ge --new --sqlite, then ge sync add"
a2="$work/a/g2"
b2="$work/b/g2"
ge_on a g2 --new --sqlite -e 'mk p/q' >>"$work/logs/ge.log"
ge_sync a add "$a2" --endpoint "$remote" --bucket bucket --prefix graphs \
  >>"$work/logs/ge-sync.log" 2>&1 || fail "ge sync add of a new graph"
[[ "$(meta "$a2" value mode)" == synced ]] || fail "ge sync add switched it to synced"
graph2=$(meta "$a2" "lower(hex(value))" graph_id)

step "device B joins both graphs, once A has uploaded them"
# a join refuses a graph id that has nothing on the remote
start_daemon a
eventually 40 "A uploads the imported graph" uploaded "$a"
eventually 40 "A uploads the created graph" uploaded "$a2"
ge_sync b join "$b" "$graph1" --endpoint "$remote" --bucket bucket \
  --prefix graphs >>"$work/logs/ge-sync.log" 2>&1 || fail "ge sync join"
ge_sync b join "$b2" "$graph2" --endpoint "$remote" --bucket bucket \
  --prefix graphs >>"$work/logs/ge-sync.log" 2>&1 || fail "ge sync join"
# ge on B before anything is downloaded: it adds the system nodes
ge_on b g1 -e ls >>"$work/logs/ge.log" 2>&1
start_daemon b
wait_converged "the imported graph reaches B" "$a" "$b"
wait_converged "the created graph reaches B" "$a2" "$b2"
# edges of simple.g, which only A has (B added the system nodes itself)
has_fact "$b" "edge|000000000000|a|pbYxBO6fzBQV" || fail "simple.g's edges on B"
has_fact "$b" "edge|000000000000|b|mc1M1cIr8iVb" || fail "simple.g's edges on B"
facts "$b" | grep -c '^data|000000000000|' >/dev/null || fail "simple.g's data on B"
facts "$b2" | grep -c '^edge|000000000000|p|' >/dev/null || fail "the second graph's edge on B"

step "edits with ge on A reach B: edges, data, a node deletion"
ge_on a g1 -e 'mk x/y' >>"$work/logs/ge.log"
ge_on a g1 -e 'text foo hello from A' >>"$work/logs/ge.log"
ge_on a g1 -e 'text bar more data' >>"$work/logs/ge.log"
ge_on a g1 -e 'rmnf b' >>"$work/logs/ge.log"
ge_on a g1 -e 'rm a' >>"$work/logs/ge.log"
wait_converged "A's edits reach B" "$a" "$b"
facts "$b" | grep -c '|b|mc1M1cIr8iVb$' >/dev/null && fail "the deleted node's edge is gone on B"
x=$(facts "$b" | awk -F'|' '$2 == "000000000000" && $3 == "x" { print $4 }')
[[ -n $x ]] || fail "mk x/y reached B"

step "edits with ge on B reach A"
ge_on b g1 -e 'mk fromb/c' >>"$work/logs/ge.log"
ge_on b g1 -e 'text bnote written on B' >>"$work/logs/ge.log"
# labels are compared exactly: these two differ only in normalization
ge_on b g1 -e $'mk "caf\xc3\xa9"' >>"$work/logs/ge.log"
ge_on b g1 -e $'mk "cafe\xcc\x81"' >>"$work/logs/ge.log"
ge_on b g1 -e 'rn fromb/c fromb/renamed' >>"$work/logs/ge.log"
wait_converged "B's edits reach A" "$a" "$b"
[[ "$(facts "$a" | grep -c '^edge|000000000000|caf')" == 2 ]] ||
  fail "both spellings of café on A"
facts "$a" | grep -c '^edge|.*|renamed|' >/dev/null || fail "the renamed edge on A"
facts "$a" | grep -c '^edge|000000000000|fromb|' >/dev/null || fail "B's edge on A"

step "reading data on B downloads its blob through B's graph-syncd"
foo=$(facts "$b" | awk -F'|' '$2 == "000000000000" && $3 == "foo" { print $4 }')
foo_hash=$(facts "$b" | awk -F'|' -v n="$foo" '$1 == "data" && $2 == n { print tolower($3) }')
[[ -n $foo_hash ]] || fail "foo has data on B"
foo_file="$b/blobs/${foo_hash:0:2}/$foo_hash"
[[ ! -e $foo_file ]] || fail "foo's blob was on B before it was wanted"
out=$(VISUAL=cat ge_on b g1 -e 'cd foo; vi' 2>&1) || fail "reading foo on B: $out"
[[ $out == *"hello from A"* ]] || fail "foo's data on B: $out"
[[ -e $foo_file ]] || fail "foo's blob is stored on B"
# ge's want, a client's (bit 4 of pinned), is gone once the blob is stored
eventually 10 "foo's want is gone on B" want_is "$b" "$foo_hash" ""

step "a pinned blob that ge reads on B: wanted by ge too, then only pinned"
ge_on a g1 -e 'text kept pinned on B' >>"$work/logs/ge.log"
wait_converged "kept reaches B" "$a" "$b"
kept=$(facts "$b" | awk -F'|' '$2 == "000000000000" && $3 == "kept" { print $4 }')
kept_hash=$(facts "$b" | awk -F'|' -v n="$kept" '$1 == "data" && $2 == n { print tolower($3) }')
[[ -n $kept_hash ]] || fail "kept has data on B"
[[ ! -e "$b/blobs/${kept_hash:0:2}/$kept_hash" ]] || fail "kept's blob was on B before it was wanted"
# while B's service is paused, the blob is pinned singly (1), as the app
# pins it, and ge asks for it (4) and waits
pause_daemon b "$b"
sqlite3 -cmd '.timeout 5000' "$b/graph.sqlite3" \
  "INSERT INTO blob_want (hash, wanted_at, pinned, error, attempts) VALUES (X'$kept_hash', 0, 1, NULL, 0)"
(VISUAL=cat ge_on b g1 -e 'cd kept; vi' >"$work/logs/kept.out" 2>&1) &
reader=$!
children+=("$reader")
eventually 10 "ge wants kept's blob as a client on B" want_is "$b" "$kept_hash" "5|0"
kill -CONT "$daemon_b"
wait "$reader" || fail "reading kept on B: $(cat "$work/logs/kept.out")"
grep -q "pinned on B" "$work/logs/kept.out" || fail "kept's data on B: $(cat "$work/logs/kept.out")"
eventually 10 "kept's want keeps only its pin on B" want_is "$b" "$kept_hash" "1|1"

step "data of realistic sizes, written by ge on one device and read on the other"
mkdir -p "$work/data"
# up to 5 MiB, through BLAKE3's tree and the service's uploads and downloads
for size in 3000 200000 1500000 5242880; do
  head -c "$size" /dev/urandom >"$work/data/$size"
done
for size in 3000 1500000; do
  copying_in "in-$size" "$work/data/$size"
  VISUAL="$work/in-$size" ge_on a g1 -e "mk big$size; cd big$size; vi" >>"$work/logs/ge.log"
done
for size in 200000 5242880; do
  copying_in "in-$size" "$work/data/$size"
  VISUAL="$work/in-$size" ge_on b g1 -e "mk big$size; cd big$size; vi" >>"$work/logs/ge.log"
done
wait_converged "the large data values" "$a" "$b"
for size in 3000 1500000; do
  copying_out "out-$size" "$work/data/$size.b"
  VISUAL="$work/out-$size" ge_on b g1 -e "cd big$size; vi" >>"$work/logs/ge.log" 2>&1 ||
    fail "reading big$size on B"
  cmp -s "$work/data/$size" "$work/data/$size.b" || fail "big$size on B differs"
done
for size in 200000 5242880; do
  copying_out "out-$size" "$work/data/$size.a"
  VISUAL="$work/out-$size" ge_on a g1 -e "cd big$size; vi" >>"$work/logs/ge.log" 2>&1 ||
    fail "reading big$size on A"
  cmp -s "$work/data/$size" "$work/data/$size.a" || fail "big$size on A differs"
done

step "a damaged blob on B is downloaded again through B's graph-syncd"
big_hash=$(facts "$b" | awk -F'|' -v n="$(facts "$b" |
  awk -F'|' '$2 == "000000000000" && $3 == "big1500000" { print $4 }')" \
  '$1 == "data" && $2 == n { print tolower($3) }')
big_file="$b/blobs/${big_hash:0:2}/$big_hash"
[[ -e $big_file ]] || fail "big1500000's blob is on B"
printf damaged >"$big_file"
rm -f "$work/data/1500000.b"
VISUAL="$work/out-1500000" ge_on b g1 -e "cd big1500000; vi" >>"$work/logs/ge.log" 2>&1 ||
  fail "reading the damaged big1500000 on B"
cmp -s "$work/data/1500000" "$work/data/1500000.b" || fail "big1500000 was repaired on B"
cmp -s "$work/data/1500000" "$big_file" || fail "the blob file was replaced on B"

step "without B's graph-syncd, reading missing data fails at once"
stop_daemon b
started=$SECONDS
out=$(VISUAL=cat ge_on b g1 -e 'cd bar; vi' 2>&1) && fail "reading bar without a service: $out"
((SECONDS - started <= 5)) || fail "failing took $((SECONDS - started))s"
[[ $out == *"sync service isn't running"* ]] || fail "the message: $out"
echo "   $out" | grep -v '^   warning' | head -n 2

step "concurrent edits converge: add-wins for edges, last writer wins for data"
stop_daemon a
make_editor edit-a "data from A"
make_editor edit-b "data from B"
# A deletes x, B concurrently adds an edge from x; both set foo's data, B
# later
ge_on a g1 -e 'rmnf x' >>"$work/logs/ge.log"
VISUAL="$work/edit-a" ge_on a g1 -e 'cd foo; vi' >>"$work/logs/ge.log"
sleep 0.05
ge_on b g1 -e 'mk x/w' >>"$work/logs/ge.log"
VISUAL="$work/edit-b" ge_on b g1 -e 'cd foo; vi' >>"$work/logs/ge.log"
# and both set the data of a node without data, A later
VISUAL="$work/edit-b" ge_on b g1 -e 'cd fromb; vi' >>"$work/logs/ge.log"
sleep 0.05
VISUAL="$work/edit-a" ge_on a g1 -e 'cd fromb; vi' >>"$work/logs/ge.log"
start_daemon a
start_daemon b
wait_converged "concurrent edits" "$a" "$b"
facts "$a" | grep -c "^edge|$x|w|" >/dev/null || fail "x keeps the edge B added concurrently"
facts "$a" | grep -c "^edge|$x|y|" >/dev/null && fail "x lost the edges A removed"
out=$(VISUAL=cat ge_on a g1 -e 'cd foo; vi' 2>&1)
[[ $out == *"data from B"* ]] || fail "the later data wins: $out"
out=$(VISUAL=cat ge_on b g1 -e 'cd fromb; vi' 2>&1)
[[ $out == *"data from A"* ]] || fail "the later data wins: $out"

step "deleting a node with data reaches the other device"
bnote=$(facts "$a" | awk -F'|' '$2 == "000000000000" && $3 == "bnote" { print $4 }')
ge_on a g1 -e 'rmnf bnote' >>"$work/logs/ge.log"
wait_converged "the deletion" "$a" "$b"
facts "$b" | grep -c "^data|$bnote|" >/dev/null && fail "bnote's data is gone on B"
facts "$b" | grep -c "^node|$bnote\$" >/dev/null && fail "bnote is gone on B"

step "a burst of concurrent edits on both devices while both services run"
make_editor edit-empty ""
burst() {
  local device=$1 i
  for ((i = 0; i < 15; i++)); do
    ge_on "$device" g1 -e "mk burst$device$i/n" >/dev/null 2>&1 || return 1
    if ((i % 5 == 4)); then
      ge_on "$device" g1 -e "rm burst$device$((i - 2))" >/dev/null 2>&1 || return 1
      VISUAL="$work/edit-empty" ge_on "$device" g1 -e "cd burst$device$((i - 1)); vi" \
        >/dev/null 2>&1 || return 1
    fi
  done
}
burst a &
burst_a=$!
burst b &
burst_b=$!
wait "$burst_a" || fail "the burst of edits on A"
wait "$burst_b" || fail "the burst of edits on B"
wait_converged "the bursts" "$a" "$b"
# 15 edges from each device, 3 of each removed
[[ "$(facts "$b" | grep -c '^edge|000000000000|burst')" == 24 ]] ||
  fail "every burst edge but the removed ones on B"
ge_on a g1 -e 'mg bursta0 burstb0' >>"$work/logs/ge.log"
wait_converged "a merge" "$a" "$b"
[[ "$(facts "$b" | awk -F'|' '$2 == "000000000000" && $3 ~ /^burst.0$/ { print $4 }' |
  sort -u | wc -l | tr -d ' ')" == 1 ]] || fail "the merged nodes are one on B"

step "a copied graph directory takes a new identity and syncs beside the original"
stop_daemon a
ge_on a g1 -e 'mk beforecopy' >>"$work/logs/ge.log"  # not uploaded yet
cp -R "$a" "$work/c/g1"
c="$work/c/g1"
ge_on c g1 -e 'mk fromcopy' >>"$work/logs/ge.log"
[[ "$(meta "$a" "hex(value)" device_id)" != "$(meta "$c" "hex(value)" device_id)" ]] ||
  fail "the copy took a new device id"
ge_on a g1 -e 'mk fromoriginal' >>"$work/logs/ge.log"
ge_sync c add "$c" --endpoint "$remote" --bucket bucket --prefix graphs \
  >>"$work/logs/ge-sync.log" 2>&1 || fail "ge sync add of a copied synced graph"
start_daemon a
start_daemon c
wait_converged "the original, the copy and B" "$a" "$b" "$c"
for edge in beforecopy fromcopy fromoriginal; do
  facts "$b" | grep -c "^edge|000000000000|$edge|" >/dev/null || fail "$edge reached B"
done

step "a copy that graph-syncd opens first takes exactly one new identity"
stop_daemon b
b_device=$(device_id "$b")
cp -R "$b" "$work/c/g1b"
cb="$work/c/g1b"
stop_daemon c
ge_sync c add "$cb" --endpoint "$remote" --bucket bucket --prefix graphs \
  >>"$work/logs/ge-sync.log" 2>&1 || fail "ge sync add of a copy"
start_daemon c
start_daemon b
eventually 20 "graph-syncd gave the copy a new device id" \
  device_id_is_not "$b_device" "$cb"
cb_device=$(device_id "$cb")
ge_on c g1b -e 'mk fromcopyofb' >>"$work/logs/ge.log"
ge_on b g1 -e 'mk fromb2' >>"$work/logs/ge.log"
[[ "$(device_id "$cb")" == "$cb_device" ]] || fail "ge gave the copy another device id"
[[ "$(device_id "$b")" == "$b_device" ]] || fail "the original took a new device id"
wait_converged "both copies of B" "$a" "$b" "$c" "$cb"
[[ "$(device_id "$cb")" == "$cb_device" ]] || fail "the copy's device id changed again"
# each device writes under one id: B's operations under B's, the copy's
# under the copy's
versions=$(sqlite3 -cmd '.timeout 5000' "$a/graph.sqlite3" \
  "SELECT hex(device) FROM version_vector ORDER BY device")
grep -qx "$b_device" <<<"$versions" || fail "B's device is in A's version vector"
grep -qx "$cb_device" <<<"$versions" || fail "the copy's device is in A's version vector"

step "graph-syncd's notice of a restored backup is shown by ge, until dismissed"
stop_daemon b
sqlite3 "$b/graph.sqlite3" ".backup '$work/b-backup.sqlite3'"
ge_on b g1 -e 'mk afterbackup' >>"$work/logs/ge.log"
start_daemon b
wait_converged "the edit after the backup" "$a" "$b"
stop_daemon b
# restored into the same file, which keeps its inode and so its copy marker:
# only the remote shows that it is a copy
sqlite3 "$b/graph.sqlite3" ".restore '$work/b-backup.sqlite3'"
start_daemon b
eventually 20 "graph-syncd gave the restored database a new device id" \
  device_id_is_not "$b_device" "$b"
out=$(ge_on b g1 -e nid 2>&1) || fail "ge on the restored graph: $out"
[[ $out == *"the sync service noted: copy detected: "*"(sync-notice)"* ]] ||
  fail "ge shows the notice: $out"
ge_sync b dismiss "$b" >>"$work/logs/ge-sync.log" 2>&1 || fail "ge sync dismiss"
out=$(ge_on b g1 -e nid 2>&1) || fail "ge after dismissing: $out"
[[ $out != *"(sync-notice)"* ]] || fail "the notice is gone: $out"
wait_converged "the restored graph" "$a" "$b" "$c" "$cb"

step "final state"
wait_converged "every device" "$a" "$b" "$c" "$cb"
wait_converged "the second graph" "$a2" "$b2"
[[ "$(facts "$a")" == "$(facts "$b")" ]] || fail "the facts differ"
for dir in "$a" "$b" "$c" "$cb" "$a2" "$b2"; do
  n=$(sqlite3 -cmd '.timeout 5000' "$dir/graph.sqlite3" "
    SELECT count(*) FROM deferred
    UNION ALL SELECT coalesce((SELECT value FROM sync_state WHERE key = 'invalid_ops'), 0)
    UNION ALL SELECT count(*) FROM sync_state WHERE key = 'last_error'" | tr '\n' ' ')
  [[ $n == "0 0 0 " ]] || fail "$dir has deferred/invalid/errors: $n $(
    sqlite3 -cmd '.timeout 5000' "$dir/graph.sqlite3" "SELECT value FROM sync_state WHERE key = 'last_error'")"
done
out=$(ge_sync a status 2>&1) || fail "ge sync status: $out"
[[ $out == *"graph id: $graph1"* && $out == *"engine: running"* ]] ||
  fail "ge sync status: $out"
[[ $out == *"pending own operations: 0"* ]] || fail "ge sync status: $out"
echo "   $(facts "$a" | grep -c '^edge') edges, $(facts "$a" | grep -c '^node') nodes," \
  "$(facts "$a" | grep -c '^data') data values on every device"

# ------------------------------------------------------------ large graphs

if [[ -n $large_edges ]]; then
  step "large graph: about $large_edges edges"
  for device in a b c; do stop_daemon "$device"; done
  python3 -I "$repo/scripts/generate-node-files.py" "$work/large.g" "$large_edges" \
    --label-bytes "$label_bytes" >"$work/logs/generate.log"
  mkdir -p "$work/la" "$work/lb"
  time_ms() { python3 -c 'import time; print(int(time.time() * 1000))'; }
  # seed operations take at most 4 MiB
  check_seed() {
    local largest
    largest=$(sqlite3 "$1/graph.sqlite3" "SELECT max(length(bytes)) FROM op")
    ((largest <= 4194304)) || fail "$1 has an operation of $largest bytes"
    sqlite3 "$1/graph.sqlite3" "SELECT count(*) || ' operations, ' || sum(length(bytes))
      || ' bytes, the largest ' || max(length(bytes)) FROM op"
  }
  t0=$(time_ms)
  ge_on la big --import-node-files "$work/large.g" -e nid >"$work/logs/large-import.log"
  t1=$(time_ms)
  ge_sync la add "$work/la/big" --endpoint "file://$work/large-remote" \
    --bucket bucket --prefix graphs >/dev/null
  t2=$(time_ms)
  seed=$(check_seed "$work/la/big")
  big=$(meta "$work/la/big" "lower(hex(value))" graph_id)
  t4=$(time_ms)
  start_daemon la
  eventually 300 "the large graph is uploaded" uploaded "$work/la/big"
  t5=$(time_ms)
  # a join refuses a graph id that has nothing on the remote
  ge_sync lb join "$work/lb/big" "$big" --endpoint "file://$work/large-remote" \
    --bucket bucket --prefix graphs >/dev/null
  start_daemon lb
  eventually 300 "the large graph reaches B" bash -c \
    "$(declare -f dump); [[ \"\$(dump '$work/la/big')\" == \"\$(dump '$work/lb/big')\" ]]"
  t6=$(time_ms)
  segments=$(find "$work/large-remote" -name '*.seg' | wc -l | tr -d ' ')
  segbytes=$(find "$work/large-remote" -name '*.seg' -exec stat -f %z {} + | paste -sd+ - | bc)
  edges=$(sqlite3 -cmd '.timeout 5000' "$work/lb/big/graph.sqlite3" "SELECT count(*) FROM edge")
  echo "   $(head -n 1 "$work/logs/large-import.log")"
  echo "   import: $((t1 - t0)) ms"
  echo "   ge sync add switching it: $((t2 - t1)) ms; $seed"
  echo "   upload by A's graph-syncd: $((t5 - t4)) ms; $segments segments, $segbytes bytes"
  echo "   download and apply by B's graph-syncd: $((t6 - t5)) ms; $edges edge tags on B"
fi

echo "PASS"
