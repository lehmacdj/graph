#!/usr/bin/env bash
# Checks that a process has exactly one SQLite, our own (shared/sqlite):
#
#   scripts/check-sqlite.sh <program or bundle>...
#
# Name everything of ours that one process loads: a program, and test bundles and
# libraries that it loads. Of a bundle, everything in it is meant, but an app inside
# it is a process of its own and is checked alone.
#
# It fails if one of them calls the SQLite of the system, if none or several have a
# copy, or if the copy isn't the version in shared/sqlite. It reads the files and
# runs none of them. The linker decides for each call which library it reaches, so
# this is known once a program is built. That a library of the system uses the
# system's SQLite, as CoreData does, is no matter: it doesn't open our databases.
#
# A copy is a definition of sqlite3_open_v2, also one that is local to the file, in
# each architecture, and its version the source id that SQLite can return
# (sqlite3_sourceid()). So check a program before its symbols are removed: one without
# any fails, but one that lacks only the local ones (strip -x) can hide a second copy.
# It is known by a message that every SQLite has, since the source id alone can also be
# the text of a test that compares it.
# We strip none that is checked. ge links direct-sqlite statically: its library, with a
# SQLite of its own, isn't looked for.
set -euo pipefail

if (( $# == 0 )); then
  echo "usage: $0 <program or bundle>..." >&2
  exit 2
fi

id='20[0-9]{2}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2} [0-9a-f]{60}[0-9a-z]{4}'
header=${SQLITE_HEADER:-$(cd "$(dirname "$0")/.." && pwd)/shared/sqlite/sqlite3.h}
ours=$(grep -E '^#define SQLITE_SOURCE_ID ' "$header" | grep -oE "$id")

fail() {
  echo "check-sqlite: $*" >&2
  exit 1
}

is_binary() {
  local start
  start=$(head -c 4 "$1" | od -An -tx1 | tr -d ' \n') || fail "$1 can't be read (tool-failed)"
  case $start in
    cffaedfe | cafebabe | cafebabf | 7f454c46) ;;
    *) return 1 ;;
  esac
}

architectures() {
  if [[ $(uname) == Darwin ]]; then xcrun lipo -archs "$1"; else echo all; fi
}

symbols() {
  if [[ $(uname) == Darwin ]]; then xcrun nm -arch "$2" -m "$1"; else nm "$1"; fi
}

# grep, for which finding nothing is no failure
matches() {
  LC_ALL=C grep "$@" || (( $? == 1 ))
}

# The names of SQLite's functions that are taken from elsewhere, with where. On a
# Mac, "from executable" or a library of ours is where our copy is.
foreign() {
  if [[ $(uname) == Darwin ]]; then
    matches -oE '\(undefined\).* _sqlite3_[a-z0-9_]+ \((from libsqlite3|dynamically looked up)\)' \
      | sed -E 's/.* _(sqlite3_[a-z0-9_]+) \((.*)\)/\1 (\2)/'
  else
    matches -oE ' U sqlite3_[a-z0-9_]+' | sed 's/ U //'
  fi
}

check() {
  local file archs arch found calls count ids message copies='' unread="can't be read (tool-failed)"
  for file in "$@"; do
    ids=$(matches -aoE "$id" "$file" | sort -u) || fail "$file $unread"
    [[ -z $ids || $ids == "$ours" ]] \
      || fail "$file has another SQLite than shared/sqlite: $ids (other-sqlite)"
    message=$(matches -acF 'near "%T": syntax error' "$file") || fail "$file $unread"
    archs=$(architectures "$file") || fail "$file $unread"
    for arch in $archs; do
      found=$(symbols "$file" "$arch" | matches -F sqlite3_) || fail "$file $unread"
      calls=$(foreign <<< "$found" | sort -u) || fail "$file $unread"
      [[ -z $calls ]] || fail "$file calls a SQLite that isn't ours:" \
        "$(head -3 <<< "$calls" | tr '\n' ',') Use CSQLite, not SQLite3, in Swift, and link" \
        "nothing with -lsqlite3 (system-sqlite)"
      count=$(matches -cE '^[0-9a-f]+ .*[ _]sqlite3_open_v2$' <<< "$found") || fail "$file $unread"
      [[ $message == 0 || $count != 0 ]] || fail "$file has a SQLite, but no symbols that tell" \
        "how many ($arch), so check it before they are removed (no-symbols)"
      while (( count-- > 0 )); do copies+="$arch: $file"$'\n'; done
    done
  done
  [[ -n $copies ]] || fail "none of these has a SQLite: $* (no-sqlite)"
  [[ -z $(cut -d: -f1 <<< "${copies%$'\n'}" | sort | uniq -d) ]] \
    || fail "one process has several copies of SQLite, and closing a database through one" \
      "drops the locks of the others (several-sqlite):"$'\n'"$copies"
  echo "check-sqlite: one SQLite, ours, in"$'\n'"${copies%$'\n'}"
}

# The programs of the process, and the apps inside, which are others.
files=() apps=()
for argument in "$@"; do
  if [[ ! -d $argument ]]; then
    [[ -f $argument ]] || fail "$argument doesn't exist (not-found)"
    files+=("$argument")
    continue
  fi
  found=$(find "$argument" -mindepth 1 -name '*.app' -prune -print -o -type f -print) \
    || fail "$argument can't be read (tool-failed)"
  while IFS= read -r file; do
    if [[ $file == *.app ]]; then
      apps+=("$file")
    elif [[ -n $file ]] && is_binary "$file"; then
      files+=("$file")
    fi
  done <<< "$found"
done
# (the bash of macOS takes an empty array for an unset one)
(( ${#files[@]} + ${#apps[@]} > 0 )) || fail "there is no program in $* (no-program)"
(( ${#files[@]} == 0 )) || check "${files[@]}"
for app in ${apps[@]+"${apps[@]}"}; do "$0" "$app"; done
