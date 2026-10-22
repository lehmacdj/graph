#!/usr/bin/env bash
# Generates the fixtures that GraphKit writes (graphkit/ next to this
# script), which the CLI's tests open (cli/src/DAL/SQLite/FixturesSpec.hs).
# See README.md.
#
#   ./generate-graphkit.sh
#
# The scenarios are Swift: the test suite GraphKitFixtureGeneration
# (Nodal/GraphKit/Tests/GraphSyncTests/GraphKitFixtureGeneration.swift),
# which writes them when GRAPHKIT_FIXTURES_OUT names a directory and is
# skipped otherwise. SwiftPM builds into $GRAPHKIT_FIXTURES_BUILD (by default
# under $TMPDIR). It runs outside the Claude Code sandbox. Everything it
# writes is in a new directory under $TMPDIR, which it prints; the fixtures
# it replaces are kept there too.

set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/../../.." && pwd)
# shellcheck source=common.sh
source "$here/common.sh"

work=$(mktemp -d "${TMPDIR:-/tmp}/graphkit-fixtures.XXXXXX")
echo "working in $work"
build=${GRAPHKIT_FIXTURES_BUILD:-${TMPDIR:-/tmp}/graphkit-fixtures-build}

GRAPHKIT_FIXTURES_OUT="$work/written" swift test \
  --package-path "$repo/Nodal/GraphKit" --scratch-path "$build" \
  --filter GraphKitFixtureGeneration >"$work/swift-test.log" 2>&1 ||
  { tail -n 40 "$work/swift-test.log" >&2; exit 1; }
grep -q 'Test synced() passed' "$work/swift-test.log" ||
  { echo "GraphKitFixtureGeneration didn't run; see $work/swift-test.log" >&2; exit 1; }

mkdir -p "$work/out/graphkit"
for g in synced new-identity; do
  compact_graph "$work/written/graphkit/$g" "$work/out/graphkit/$g"
done
replace_dir "$work/out/graphkit" "$here/graphkit" "$work/previous-graphkit"
echo "wrote $here/graphkit (the previous fixtures are in $work/previous-graphkit)"
