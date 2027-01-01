#!/usr/bin/env bash
set -euo pipefail

if (( $# > 1 )) || [[ $# == 1 && $1 != --lean-only ]]; then
  echo "Usage: bash formalization/check.sh [--lean-only]" >&2
  exit 2
fi

# Each proof is standalone and needs only Lean.
here=$(dirname "$0")
python3 "$here/../docs/check-docs.py"
python3 "$here/check_rules.py"
for file in "$here"/lean/*.lean; do
  echo "Checking $file"
  timeout --kill-after=3s 30s lean +v4.32.2 -M 640 -j 1 \
    -DwarningAsError=true "$file"
done

if [[ $# == 0 ]]; then
  timeout --kill-after=3s 600s python3 -B -m unittest discover \
    -s "$here" -p 'test_*.py'
  timeout --kill-after=3s 600s uv run --script \
    "$here/reader/test_read_bucket.py"
  exec bash "$here/tla/check.sh"
fi
