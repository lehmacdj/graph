#!/usr/bin/env bash
# Tests commits on top of the local main, and lands them there if all passes:
#
#   scripts/merge.sh [--dry-run] [--first] [--keep-workspaces] <revset>...
#
#   --dry-run         test, but don't land
#   --first           run the suites in slot.py's place "first" (only for what
#                     the coordinator named as most urgent)
#   --keep-workspaces don't remove finished workspaces
#
# Run it outside the sandbox. The end of the output is the result, and the exit
# code 0 if they landed, 3 if a dry run passed, 2 for wrong usage; after any
# other, main is as it was, or the result says that someone else moved it too. It
# never pushes. On top of what lands comes a commit with the reading list of
# rules and tests (formalization/reading_list.py), if that changed.
#
# Copies of the commits are tested in a jj workspace of its own,
# tmp/landing/ws in the default workspace, and land as they are. What the
# default workspace has above main, such as a private commit, moves on top of
# them. A suite that has passed for a tree doesn't run for it again on that day,
# so after a failure by chance, start it again. If main moves meanwhile, it starts over
# with what that calls for. After landing, it removes the workspaces below tmp/
# and local/ that were on the commits, if all in them is on main or build
# output, and nothing uses them. Then it names the code that nothing uses since
# this landing (scripts/unused.py), which is only a hint. tmp/landing can be
# deleted when nothing runs, after "jj workspace forget landing"; it has the
# logs, which nothing else deletes.
set -euo pipefail

stop() { reason=$*; exit 1; }
say() { echo "$(date +%H:%M:%S) $*" || true; }
usage() { sed -n '2,/^set/s/^# \{0,1\}//p' "$0" >&2; trap - EXIT; exit 2; }
needs() {
  local each
  for each; do
    command -v "$each" > /dev/null || stop "this needs $each"
  done
}

# jj in the default workspace, and in the one for tests: it prints and takes
# paths relative to the directory. What it starts must not keep the locks.
j() (cd "$repo" && exec jj --no-pager --color never "$@" 7>&- 8>&- 9>&-)
w() (cd "$ws" && exec jj --quiet --no-pager --color never "$@" 7>&- 8>&- 9>&-)
# A failure of jj ends the script only from an assignment. Inside [[ ]] it
# would look like "none", so only comparisons with a commit are made there.
ids() { j log --ignore-working-copy --no-graph -T 'commit_id ++ "\n"' -r "$@"; }
titles() {
  j log --ignore-working-copy --no-graph --reversed \
    -T 'commit_id.short() ++ " " ++ description.first_line() ++ "\n"' -r "$@"
}
g() { git --no-optional-locks -c core.quotePath=false --git-dir="$git_dir" "$@"; }
any_of() { sed -n 's/..*/present(&)/p' | paste -sd '|' -; } # ids to a revset

finish() {
  local status=$? job
  trap '' INT TERM HUP
  set +e
  for job in $(jobs -p); do
    kill -TERM -- "-$job" 2> /dev/null
    wait "$job" # on-ram-disk.sh removes its disk
    # The rest of the group can end a moment later, and has the lock until then.
    for _ in {1..100}; do kill -0 -- "-$job" 2> /dev/null && sleep 0.1 || break; done
  done
  [[ -z $sim ]] || xcrun simctl shutdown "$sim" 2> /dev/null
  echo
  if [[ $landed ]]; then
    status=0
    printf 'LANDED: main is %s\n' "$(titles main)"
    [[ $tip == "$tested" ]] || echo "with your last commit below it: $(titles "$tested")"
  elif [[ $published ]]; then
    status=1
    echo "LANDED, BUT main ISN'T THE TESTED COMMIT $tip." \
      "Someone moved it without tmp/merge.lock: jj bookmark list main"
  elif [[ $passed_dry ]]; then
    status=3
    echo "DRY RUN PASSED: nothing landed"
  else
    status=1
    echo "NOT LANDED: ${reason:-a command failed (see above)}"
  fi
  [[ -z $published || -z $dropped ]] \
    || printf 'abandoned the originals:\n%s\n' "$dropped"
  printf '%s' "$warnings$results"
  [[ ! -d $logs ]] || echo "logs: $logs"
  exit "$status"
}

# ---- the commits

look_at_commits() {
  local set bad below
  refuse() {
    bad=$(titles "($set) & ($1)")
    [[ -z $bad ]] || stop "$2: $bad"
  }
  [[ $commits ]] || stop "there are no such commits"
  set=$(any_of <<< "$commits")
  refuse '::main' "already on main"
  refuse "$private" "private"
  refuse 'immutable()' "immutable"
  refuse 'conflicts()' "with conflicts"
  refuse 'description(exact:"") | description(regex:"^wip:")' "wip"
  refuse 'empty()' "empty"
  refuse 'merges()' "with several parents"
  refuse 'files("docs/reading-list")' \
    "with changes of docs/reading-list, which only this script writes"
  echo "to land:"
  titles "$set"
  below=$(titles "main..($set) ~ ($set)")
  [[ -z $below ]] || printf 'NOT INCLUDED, though below them:\n%s\n' "$below"
}

# Makes $tested, the last of the copies on top of $base, and checks it out. main
# moves to $tip, which can have the reading list on top of that.
copy() {
  local commit bad pin module=$ws/cli/haskeline
  if [[ ! -e $ws/.jj ]]; then
    [[ ! -e $ws ]] || stop "$ws is there, but is no workspace"
    j workspace add --name landing -r main "$ws" || stop "can't make $ws" \
      "(if it was deleted: jj workspace forget landing)"
  fi
  w workspace update-stale \
    || stop "$ws can't be used; delete it, and jj workspace forget landing"
  w abandon 'main..@' # what the run before left
  base=$(ids main)
  w new "$base"
  copies=''
  for commit in $commits; do
    w duplicate "$commit" --insert-before @
    tested=$(ids 'landing@-')
    copies+="$commit $tested"$'\n'
  done
  bad=$(titles "conflicts() & $base..$tested")
  [[ -z $bad ]] || stop "conflicts on top of main: $bad"
  bad=$(titles "empty() & $base..$tested")
  [[ -z $bad ]] || stop "main has these changes already: $bad"
  tree=$(g rev-parse "$tested^{tree}").$self
  tip=$tested

  # jj leaves submodules alone.
  pin=$(g rev-parse -q --verify "$tested:cli/haskeline") || return 0
  [[ -e $repo/cli/haskeline/.git ]] \
    || stop "run this in $repo: git submodule update --init"
  [[ -e $module/.git ]] || git clone -q "$repo/cli/haskeline" "$module"
  m() { git --git-dir="$module/.git" --work-tree="$module" "$@"; }
  m cat-file -e "$pin" 2> /dev/null || m fetch -q origin "$pin"
  m checkout -q --detach "$pin"
  bad=$(m status --porcelain)
  [[ -z $bad ]] || stop "$module has changes: $bad"
}

# ---- the tests

suites_for() { # <from> <to>
  local files file
  # (Without renames, git names the old path too.)
  files=$(g diff --name-only --no-renames "$1" "$2") || return
  while IFS= read -r file; do
    case $file in
      docs/storage-sync-vectors/*) echo formalization ge graphkit ;;
      docs/storage-sync-next/local-database.md) echo ge graphkit ;;
      formalization/*) echo formalization ;;
      shared/syntax.json) echo examples formalization ge ;;
      cli/docs/commands.md | cli/docs/path-language.md) echo examples ;;
      docs/* | *.md) ;; # these are always checked
      # The suites of ge and GraphKit each run the program of the other, too.
      cli/*) echo examples ge graphkit ;;
      Nodal/GraphKit/*) echo formalization catalyst ge graphkit nodal ;;
      Nodal/*) echo catalyst nodal ;;
      shared/* | scripts/*sqlite*) echo catalyst examples ge graphkit nodal ;;
      *) echo "no suite tests $file" >&2 ;;
    esac
  done <<< "$files"
}
has() { # <words> <word>...: any of them
  local word
  for word in "${@:2}"; do
    [[ " ${1//$'\n'/ } " != *" $word "* ]] || return 0
  done
  return 1
}

# run <name> <directory> <command>...: leaves the exit code in $code. The
# command gets a process group of its own, so that all of it can be stopped. It
# keeps the lock, so that nothing else builds there if only this script is killed.
run() {
  local name=$1 directory=$ws/$2 started=$SECONDS
  shift 2
  say "$name"
  code=0
  set -m
  (cd "$directory" && exec "$@") > "$logs/$name.log" 2>&1 < /dev/null &
  set +m
  wait $! || code=$?
  took="$((SECONDS - started)) s, $name.log"
}
must() { # like run, but a failure ends the script
  run "$@"
  (( code == 0 )) || stop "$1 failed (exit $code):" \
    "$(grep -am 1 'error:' "$logs/$1.log" || tail -n 1 "$logs/$1.log")"
}
passed() { # <suite> <what>
  local changed
  changed=$(w diff --name-only)
  [[ -z $changed ]] || stop "the build changed committed files: $changed"
  echo "$2, $took in $logs" > "$state/passed/$tree.$1"
  results+="$1: passed, $2, $took"$'\n'
}
# Takes one place for all suites, since a landing that asks for one after the other
# goes to the end of the line each time. What holds it reads from fd 7, which the
# suites have too: so it ends after them, also if only this script is killed.
take_place() {
  say "waiting for a place"
  mkfifo "$logs/place"
  set -m
  "$here/slot.py" "$place" sh -c 'echo > "$0" && read -r _' "$logs/has-place" \
    < "$logs/place" > "$logs/place.log" 2>&1 &
  set +m
  holder=$!
  exec 7> "$logs/place"
  until [[ -e $logs/has-place ]]; do
    kill -0 "$holder" 2> /dev/null || stop "no place: $(tail -n 1 "$logs/place.log")"
    sleep 1 &
    wait $!
  done
}
leave_place() {
  exec 7>&-
  kill -TERM -- "-$holder" 2> /dev/null || true
  wait "$holder" || true
}
suite() { # like run, but counts the tests
  local count
  has "$missing" "$1" || return 0
  run "$1" "$2" "${@:3}"
  count=$({ grep -aoE 'All [0-9]+ tests passed|Test run with [0-9]+ test|Ran [0-9]+ test' \
    "$logs/$1.log" || true; } | awk '{ gsub(/[^0-9]/, ""); n += $0 } END { print n + 0 }')
  if (( code == 0 && count > 0 )); then passed "$1" "$count tests"; return; fi
  failed+=" $1"
  results+="$1: FAILED, exit $code, $count tests, $took"$'\n'
}

check_quickly() {
  local version files file haskell=()
  files=$(g diff --name-only --no-renames --diff-filter=d "$base" "$tested" -- 'cli/*.hs')
  while IFS= read -r file; do
    [[ -z $file ]] || haskell+=("$file")
  done <<< "$files"
  # As on GitHub, and before stack can change the cabal file, which ormolu reads.
  if [[ $files ]]; then
    needs ormolu
    version=$(sed -n 's/^ *version: //p' "$ws/.github/workflows/cli.yml")
    [[ $(ormolu --version) == "ormolu $version"[[:space:]]* ]] \
      || stop "ormolu isn't version $version, which GitHub uses"
    must ormolu '' ormolu --color never --check-idempotence --mode check \
      "${haskell[@]}"
  fi
  must rules '' python3 -B formalization/check_rules.py
  must reading-list '' python3 -B formalization/reading_list.py
  must docs '' python3 -B docs/check-docs.py
}

test_copies() {
  local each called='' missing='' failed='' holder='' syncd ge ios \
    swift_flags=(-Xswiftc -warnings-as-errors) build=("$here/slot.py" build)
  # The same for Xcode, but not for packages of others, whose warnings it silences.
  local xcode_flags=('SWIFT_TREAT_WARNINGS_AS_ERRORS=$(AS_ERRORS_$(SWIFT_SUPPRESS_WARNINGS))'
    AS_ERRORS_YES=NO AS_ERRORS_NO=YES AS_ERRORS_=YES)
  results=''
  called=$(suites_for "$base" "$tested")
  for each in $all_suites; do
    has "$called" "$each" || continue
    if [[ -e $state/passed/$tree.$each ]]; then
      results+="$each: passed before, $(cat "$state/passed/$tree.$each")"$'\n'
    else missing+=" $each"
    fi
  done
  say "suites to run:${missing:- none}"

  if has "$missing" formalization; then
    needs lean java timeout
    export TLA2TOOLS=${TLA2TOOLS:-$HOME/.local/share/tla/tla2tools-1.7.4.jar}
    [[ -e $TLA2TOOLS ]] || stop "TLA2TOOLS must be the path of tla2tools.jar"
  fi
  if has "$missing" ge graphkit; then needs swift; fi
  if has "$missing" examples ge graphkit; then needs stack; fi
  if has "$missing" catalyst nodal; then
    needs xcrun
    xcodebuild -version > /dev/null || stop "this needs Xcode"
  fi

  # All builds first: they needn't wait for a place for suites.
  if has "$missing" ge graphkit; then
    must graphkit-build Nodal/GraphKit "${build[@]}" \
      swift build --build-tests "${swift_flags[@]}"
    syncd=$(cd "$ws/Nodal/GraphKit" \
      && swift build --show-bin-path "${swift_flags[@]}")/graph-syncd-for-tests
    [[ -x $syncd ]] || stop "there is no $syncd"
  fi
  if has "$missing" examples ge graphkit; then
    must ge-build cli "${build[@]}" \
      stack build --test --no-run-tests --fast --pedantic
    ge=$(cd "$ws/cli" && stack path --local-install-root)/bin/ge
    [[ -x $ge ]] || stop "there is no $ge"
  fi
  if has "$missing" nodal; then
    # A simulator of its own, so that nobody else's tests use it.
    sim=$(xcrun simctl list devices available \
      | sed -nE 's/^ *graph-landing \(([0-9A-F-]{36})\).*/\1/p')
    [[ $sim ]] || sim=$(xcrun simctl create graph-landing "iPhone 17") \
      || stop "Xcode can't make a simulator of an iPhone 17"
    ios=(-project Nodal.xcodeproj -scheme Nodal
      -destination "platform=iOS Simulator,id=$sim"
      -derivedDataPath "$state/dd-ios")
    must nodal-build Nodal "${build[@]}" xcodebuild build-for-testing \
      "${ios[@]}" "${xcode_flags[@]}"
  fi
  if has "$missing" catalyst; then
    must catalyst Nodal "${build[@]}" xcodebuild build \
      -project Nodal.xcodeproj -scheme Nodal \
      -destination 'platform=macOS,variant=Mac Catalyst' \
      -derivedDataPath "$state/dd-mac" CODE_SIGNING_ALLOWED=NO \
      "${xcode_flags[@]}"
    passed catalyst built
  fi

  [[ -z ${missing/ catalyst/} ]] || take_place
  suite formalization '' bash formalization/check.sh
  if has "$missing" examples; then
    must examples cli docs/check-examples.py --bin "$ge" \
      docs/commands.md docs/path-language.md
    passed examples "all examples"
  fi
  suite ge cli env "XDG_DATA_HOME=$state/xdg" "GRAPH_SYNCD_FOR_TESTS=${syncd:-}" \
    ../scripts/on-ram-disk.sh stack test --fast --pedantic
  suite graphkit Nodal/GraphKit env "XDG_DATA_HOME=$state/xdg" "GE=${ge:-}" \
    ../../scripts/on-ram-disk.sh swift test "${swift_flags[@]}"
  suite nodal Nodal xcodebuild test-without-building "${ios[@]:-}" \
    -parallel-testing-enabled NO -resultBundlePath "$logs/nodal.xcresult" \
    -only-testing:NodalTests
  [[ -z $holder ]] || leave_place
  [[ -z $failed ]] || stop "failed:$failed"
}

# After main has moved: what passed before still counts if the difference
# between both trees doesn't call for it.
keep_results() { # <commit tested before>
  local before marker name affected
  before=$(g rev-parse "$1^{tree}").$self
  affected=$(suites_for "$1" "$tested")
  for marker in "$state/passed/$before".*; do
    name=${marker##*.}
    if [[ ! -e $marker || $before == "$tree" ]] || has "$affected" "$name"
    then continue; fi
    cp -p "$marker" "$state/passed/$tree.$name"
  done
}

# ---- landing

write_reading_list() {
  local changed
  must reading-list '' python3 -B formalization/reading_list.py --write
  changed=$(w diff --name-only docs/reading-list)
  [[ $changed ]] || return 0
  w commit -m "Update the reading list" docs/reading-list
  tip=$(ids 'landing@-')
}

# Runs jj on top of the operation $op, and makes the result $op. Nobody sees it
# before it is integrated, so a merge is there as a whole or not at all.
try() {
  local out
  out=$(j --at-op "$op" --no-integrate-operation "$@" 2>&1) \
    || stop "jj $1 failed: $out"
  op=$(sed -n 's/.*--no-integrate-operation was requested: //p' <<< "$out")
  [[ $op ]] || stop "jj $1 named no operation: $out"
}
newest() { j op log --ignore-working-copy --no-graph -n 1 -T id; }

# Tries the landing as far as $op. Leaves $op empty if main has moved.
prepare() {
  local bad others above='main..default@' pairs old needed drop
  op=''
  j status > /dev/null \
    || stop "jj status failed in $repo (see above for what repairs it)"
  before=$(newest)
  [[ $(ids main) == "$base" ]] || return 0
  bad=$(titles "::($private & ::default@) ~ ::main ~ $private")
  [[ -z $bad ]] || stop "between main and the private commit (if a merge" \
    "stopped halfway, move main there or abandon them): $bad"
  [[ $(ids "roots($above)-") == "$base" ]] \
    || stop "the default workspace isn't on top of main. After half a merge," \
      "run there: jj rebase -s 'roots(main..@)' -d main"
  others=$(titles "working_copies() & (roots($above)::) ~ default@")
  [[ -z $others ]] || stop "other workspaces are above what the default" \
    "workspace has on top of main: $others"

  op=$before
  # (Skips the originals, if they are there.)
  try rebase --skip-emptied -s "roots($above)" -d "$tip"
  try bookmark move main --to "$tip"
  bad=$(titles "conflicts() & $above" --at-op "$op")
  [[ -z $bad ]] || stop "in the default workspace, this would conflict: $bad"

  # Originals, by their ids: one that was amended meanwhile is another commit.
  # Those that something still needs wait for a later run, which abandons them
  # only if the copy, whose id is beside theirs, is still in main.
  pairs=$(cat "$state/originals"; printf '%s' "$copies")
  old=$(cut -d ' ' -f 2 <<< "$pairs" | any_of)
  old=$(ids "($old) & ::main" --at-op "$op")
  pairs=$(grep -F "${old//$'\n'/$'\n' }" <<< "$pairs" | sort -u)
  old=$(cut -d ' ' -f 1 <<< "$pairs" | any_of)
  old="(($old) & ::visible_heads() & mutable() ~ ::main)"
  needed="::((($old)+ ~ $old) | working_copies() | bookmarks() | remote_bookmarks() | tags())"
  drop=$(ids "$old ~ $needed" --at-op "$op")
  originals=$(ids "$old & $needed" --at-op "$op")
  [[ -z $originals ]] || originals=$(grep -F "$originals" <<< "$pairs")
  dropped=''
  [[ -n $drop ]] || return 0
  drop=$(any_of <<< "$drop")
  dropped=$(titles "$drop" --at-op "$op")
  try abandon "$drop"
}

land() {
  local found
  exec 8>> "$repo/tmp/merge.lock" # who lands by hand holds it too
  lockf -s -t 900 8 || stop "tmp/merge.lock was taken for 15 minutes"
  prepare
  j status > /dev/null # makes an edit since then an operation, too
  if [[ $op && $(newest) == "$before" ]]; then
    trap '' INT TERM HUP
    j op integrate "$op"
    published=1
    found=$(ids main) || true
    [[ $found != "$tip" ]] || landed=1
    printf '%s\n' "$originals" > "$state/originals"
    j workspace update-stale \
      || warnings+="run this in $repo: jj workspace update-stale"$'\n'
    # An edit in the moment since the check is only in a second version of @.
    found=$(j log --ignore-working-copy --no-graph -T change_id -r default@)
    found=$(ids "change_id($found) & divergent()")
    [[ -z $found ]] || warnings+="AN EDIT in $repo came during the landing."$'\n'"Its files may miss it; these are both versions: ${found//$'\n'/ }"$'\n'
  else
    say "main or the repository changed meanwhile: once more"
  fi
  exec 8>&-
}

# ---- finished workspaces

# Prints "finished", or why the workspace has to stay. -e doesn't hold in here,
# so each failure has to be a reason too.
check_workspace() ( # <name> <directory>
  name=$1 dir=$2 folder=${2#"$repo"/} module=$2/cli/haskeline
  keep() { echo "$*"; exit; }
  x() (cd "$dir" && exec jj --no-pager --color never "$@" 9>&-)

  [[ $dir == "$repo"/tmp/* || $dir == "$repo"/local/* ]] \
    || keep "it isn't below tmp or local"
  [[ $name$dir != *[!A-Za-z0-9/._-]* ]] || keep "unusual characters in $folder"
  [[ -d $dir ]] || keep "there is no $folder"
  # (In a repository of its own, .jj/repo is no file.)
  [[ $(x --ignore-working-copy root) == "$dir"
    && $dir/.jj/$(cat "$dir/.jj/repo") -ef $repo/.jj/repo
    && $(x log --ignore-working-copy --no-graph -T commit_id -r @) \
      == "$(ids "$name@")" ]] || keep "$folder isn't that workspace"
  [[ $here/ != "$dir"/* && $(pwd -P)/ != "$dir"/* ]] \
    || keep "this script was started there"

  known=$(x file list --ignore-working-copy) || keep "jj file list failed"
  if [[ -e $module/.git ]]; then
    m() { git --no-optional-locks -c core.quotePath=false -C "$module" "$@"; }
    out=$(m status --porcelain) || keep "git status failed in cli/haskeline"
    [[ -z $out ]] || keep "changes in cli/haskeline"
    out=$(m rev-list --all --reflog HEAD \
      | git -C "$repo/cli/haskeline" cat-file --batch-check \
      | sed -n '/missing$/p') || keep "can't compare the commits of cli/haskeline"
    [[ -z $out ]] || keep "commits of its own in cli/haskeline"
    out=$(m ls-files | sed 's|^|cli/haskeline/|') || keep "git ls-files failed"
    known+=$'\n'$out
  fi
  # Everything but build output.
  out=$(cd "$dir" && find . \( -path ./.jj -o -path ./.git -type f \
    -o -path ./cli/haskeline/.git -o -type d \( -name .stack-work \
    -o -name .build -o -name .swiftpm -o -name dist-newstyle -o -name dd \
    -o -name DerivedData -o -name node_modules -o -name __pycache__ \) \) \
    -prune -o ! -type d -print | sed 's|^\./||') || keep "find failed"
  # (Not with comm, since a failure in a <( ) would look like "none".)
  out=$(printf '%s\n' "$known" // "$out" | LC_ALL=C awk '
    $0 == "//" { found = 1; next }
    !found { known[$0]; next }
    !($0 in known)') || keep "awk failed"
  [[ -z $out ]] || keep "files that aren't committed, such as ${out%%$'\n'*}"

  # These come last, so that there is little time for an edit after them.
  out=$(LC_ALL=C lsof -nPw -Fn) || keep "lsof failed"
  out=$(awk -v dir="n$dir" '/^p/ { pid = substr($0, 2) }
    $0 == dir || index($0, dir "/") == 1 { print pid; exit }' <<< "$out") \
    || keep "awk failed"
  [[ -z $out ]] || keep "process $out uses it"
  x status > /dev/null || keep "jj status failed there"
  out=$(titles "main..$name@ ~ ($on_main) ~ (empty() & description(exact:''))" \
    | sed 's/ $/ (no description)/') || keep "jj log failed"
  [[ -z $out ]] || keep "not on main: ${out//$'\n'/, }"
  echo finished
)

remove_finished_workspaces() {
  local name names dir why held held_here on_main
  names=$(j workspace list --ignore-working-copy -T 'name ++ "\n"')
  held=$(any_of <<< "$commits")
  # Those whose copies are on main, also from landings before.
  on_main=$(cut -d ' ' -f 1 <<< "$originals" | any_of)
  for name in $names; do
    [[ $name != default && $name != landing ]] || continue
    held_here=$(ids "($held) & ::\"$name\"@") || continue
    [[ $held_here ]] || continue
    dir=$(j workspace root --ignore-working-copy --name "$name") || dir=''
    why=$(check_workspace "$name" "$dir") || true
    if [[ $why != finished ]]; then
      results+="kept the workspace $name: ${why:-a check failed}"$'\n'
    elif ! j workspace forget "$name"; then
      results+="kept the workspace $name: jj can't forget it"$'\n'
    elif ! rm -rf -- "$dir"; then
      results+="forgot the workspace $name, but can't delete all of $dir"$'\n'
    else
      results+="removed the finished workspace $name, ${dir#"$repo"/}"$'\n'
    fi
  done
}

# ---- unused code

# Names what unused.py didn't find after the landing before this one.
report_unused() {
  local half stores known found new
  for half in haskell swift; do
    stores=()
    [[ $half == haskell ]] || stores=("$ws/Nodal/GraphKit/.build/out"
      "$state"/dd-{ios,mac}/Index.noindex/DataStore)
    known=$state/unused-$half
    touch "$known"
    run "unused-$half" '' python3 -B scripts/unused.py "$half" "${stores[@]}"
    if (( code > 1 )); then
      results+="can't tell what $half code is unused: $(tail -n 1 "$logs/unused-$half.log")"$'\n'
      continue
    fi
    # (Without the lines, which move.)
    found=$(sed -nE 's/:[0-9]+: error: /: /p' "$logs/unused-$half.log")
    new=$(grep -vxFf "$known" <<< "$found") || true
    [[ -z $new ]] || results+="new unused code, to remove or to list in scripts/unused.txt:"$'\n'"$new"$'\n'
    printf '%s\n' "$found" > "$known"
  done
}

main() {
  local set='' dry='' place=suite each last='' keep_workspaces=''
  while (( $# )); do
    case $1 in
      --dry-run) dry=1 ;;
      --first) place=first ;;
      --keep-workspaces) keep_workspaces=1 ;;
      -*) usage ;;
      *) set+="${set:+ | }($1)" ;;
    esac
    shift
  done
  [[ $set ]] || usage

  [[ $(uname) == Darwin ]] || stop "this needs macOS"
  needs jj git python3 lockf
  jj op integrate --help > /dev/null 2>&1 \
    || stop "this needs a newer jj, with 'jj op integrate'"
  # Here, since @ means the workspace in which the script was started.
  commits=$(jj --no-pager --color never log --ignore-working-copy --no-graph \
    --reversed -T 'commit_id ++ "\n"' -r "$set") || stop "jj doesn't take $set"
  here=$(cd "$(dirname "$0")" && pwd -P)
  # (jj workspace root --name default fails if an older jj made it.)
  repo=$(cd "$here" && jj --ignore-working-copy root)
  [[ -d $repo/.jj/repo ]] \
    || repo=$(cd "$repo/.jj" && cd "$(cat repo)/../.." && pwd -P)
  each=$(ids default@)
  [[ $(ids @) == "$each" ]] \
    || stop "$repo isn't the workspace with the name default"
  git_dir=$(j --ignore-working-copy git root)
  state=$repo/tmp/landing
  ws=$state/ws
  mkdir -p "$state/passed" "$state/xdg"
  touch "$state/originals"
  # What passed counts for a day, since the tools can change, and only for this
  # version of the script.
  self=$(git hash-object "$here/${0##*/}")
  find "$state/passed" -type f -mmin +1440 -delete
  exec 9>> "$state/lock"
  lockf -s -t 0 9 \
    || stop "another merge.sh runs, or what a killed one started ($state/lock)"

  look_at_commits
  while [[ -z $published ]]; do
    copy
    prepare # to know now if it couldn't land
    [[ $op ]] || continue
    [[ -z $last ]] || keep_results "$last"
    logs=$state/logs/$(date +%Y%m%d-%H%M%S)
    mkdir -p "$logs"
    check_quickly
    test_copies
    last=$tested
    [[ -z $dry ]] || { passed_dry=1; exit; }
    write_reading_list
    land
  done
  # (Whatever fails in this, the landing is a success: see finish.)
  if [[ $landed && -z $keep_workspaces ]]; then remove_finished_workspaces; fi
  [[ ! $landed ]] || report_unused
}

all_suites='formalization catalyst examples ge graphkit nodal'
private='description(regex:"^priv(|ate)[^:]*:")'
reason='' published='' landed='' passed_dry='' dropped='' warnings='' results='' logs='' sim=''
trap finish EXIT
trap 'stop interrupted' INT TERM HUP
trap : PIPE # a reader that went away doesn't change what happens
main "$@"; exit # on one line, so that an edit of this file doesn't reach a run
