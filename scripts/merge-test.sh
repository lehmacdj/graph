#!/usr/bin/env bash
# Tests merge.sh in throwaway jj repositories that need no build: a stub is its
# suite "formalization". What it leaves is in the directory that it names. A few minutes.
set -euo pipefail

merge_sh=$(cd "$(dirname "$0")" && pwd -P)/merge.sh
top=$(cd "$(mktemp -d "${TMPDIR:-/tmp}/merge-test.XXXXXX")" && pwd -P)
cd "$top"
echo "in $top"
REAL_JJ=$(command -v jj)
export REAL_JJ PATH=$top/bin:$PATH JJ_CONFIG=$top/jj.toml TLA2TOOLS=/dev/null
export RUNS=$top/runs IN_LINE='' IN_SUITE='' WHEN_LISTED='' WHEN_PREPARING='' WHEN_LANDING='' repo=''
export WHEN_FORGETTING='' IN_LSOF=''
printf '[user]\nname = "Test"\nemail = "test@example.com"\n' > jj.toml
mkdir bin
for tool in lean java timeout; do ln -s /usr/bin/true "bin/$tool"; done
cat > bin/jj << 'EOF'
#!/usr/bin/env bash
[[ "$*" != *"commit -m"* ]] || eval "$WHEN_LISTED"
[[ "$*" != *"bookmark move"* ]] || eval "$WHEN_PREPARING"
[[ "$*" != *"op integrate"* || "$*" == *--help* ]] || eval "$WHEN_LANDING"
[[ "$*" != *"workspace forget"* ]] || eval "$WHEN_FORGETTING"
exec "$REAL_JJ" "$@"
EOF
cat > bin/lsof << 'EOF'
#!/usr/bin/env bash
eval "$IN_LSOF"
exec /usr/sbin/lsof "$@"
EOF
cat > check.sh << 'EOF'
echo run >> "$RUNS"
eval "$IN_SUITE"
echo "Ran 1 test"
EOF
# Its rules are the files docs/rule*.
cat > reading_list.py << 'EOF'
import pathlib, sys
rules = sorted(path.name for path in pathlib.Path("docs").glob("rule*"))
if "rule-unreadable" in rules:
    sys.exit("docs/rule-unreadable:1: error: can't read it")
if rules and sys.argv[1:] == ["--write"]:
    pathlib.Path("docs/reading-list").mkdir(exist_ok=True)
    pathlib.Path("docs/reading-list/README.md").write_text(" ".join(rules))
EOF
# What it finds is in docs/unused-<language>.
cat > unused.py << 'EOF'
import pathlib, sys
path = pathlib.Path("docs/unused-" + sys.argv[1])
if path.exists():
    print(path.read_text(), end="")
    sys.exit(1 if ": error: " in path.read_text() else 2)
EOF
# Lands a commit with the given file by hand, but only once.
cat > arrive << 'EOF'
cd "$repo/../w"
[[ -z $(jj log --no-graph -r 'description(substring:"arrived")') ]] || exit 0
jj new main && echo > "$1" && jj ci -m arrived
arrived=$(jj log --no-graph -r @- -T commit_id)
cd "$repo"
jj rebase -s 'roots(main..@)' -d "$arrived"
jj bookmark move main --to "$arrived"
EOF
chmod +x bin/jj bin/lsof

fail() { echo "FAILED: $*"; cat "$top/out"; exit 1; }
is() { [[ $1 == "$2" ]] || fail "$3: '$1', not '$2'"; }
log() { jj log --ignore-working-copy --no-graph --reversed "$@"; }
titles() { log -T 'description.first_line() ++ ","' -r "$1"; }
runs() { is "$(wc -l < "$RUNS" | tr -d ' ')" "$1" "runs of the suite"; }

no_place() { # is held any more, a moment later
  for _ in 1 2 3 4 5 6; do pgrep -f "$repo/.*/has-place" > /dev/null || return 0; sleep 0.5; done
  fail "a place is still held"
}

# Starts a test in a repository of its own, whose workspace w has a commit.
new() { # <name> [private]
  echo "$1"
  repo=$top/$1/r
  mkdir -p "$repo/scripts" "$repo/formalization" "$repo/docs"
  cd "$repo"
  : > "$RUNS"
  cp "$merge_sh" scripts/
  printf '#!/bin/sh\neval "$IN_LINE"\nshift; exec "$@"\n' > scripts/slot.py
  chmod +x scripts/slot.py
  cp "$top/check.sh" "$top/reading_list.py" formalization/
  cp "$top/unused.py" scripts/
  touch formalization/check_rules.py docs/check-docs.py
  printf '%s\n' tmp local > .gitignore
  seq 100 > formalization/öld
  {
    jj git init --colocate && jj ci -m base && jj b c main -r @-
    [[ $# == 1 ]] || { echo > private && jj ci -m 'priv: mine'; }
    echo edit > edit
    jj workspace add --name w -r main ../w
  } &> "$top/out"
  commit feature touch formalization/feature
}
commit() { # <title> <command>...: sets $commit
  (cd "$repo/../w" && jj new main && "${@:2}" && jj ci -m "$1") &> "$top/out"
  commit=$(log -T commit_id -r w@-)
}
merge() { # <expected exit code> [<option>...]
  local code=0
  scripts/merge.sh "${@:2}" "$commit" &> "$top/out" || code=$?
  is "$code" "$1" "exit code"
}
main_is() { # <titles> <titles of what the default workspace has above it>
  is "$(titles 'main ~ root() | ::main ~ root()')" "$1" main
  is "$(titles 'main..@')" "$2" "above main"
  is "$(titles 'conflicts()')" "" conflicts
  is "$(jj diff --name-only)$(cat edit)" editedit "the default workspace"
}

new with-private private
merge 0
main_is base,feature, "priv: mine,,"
[[ -e formalization/feature ]] || fail "the default workspace has old files"
is "$(titles "$commit & ::visible_heads()")" feature, "original under a workspace"
original=$commit
commit next touch docs/next
merge 0
main_is base,feature,next, "priv: mine,,"
is "$(titles "$original & ::visible_heads()")" "" "original without a workspace"
runs 1

new without-private
(cd ../w && merge 0) # from another workspace
main_is base,feature, ,

new in-the-default-workspace
(jj rebase -s @ -d "$commit" && jj workspace forget w) &> "$top/out"
merge 0
main_is base,feature, ,
is "$(titles 'description(substring:"feature")')" feature, "copies"
! grep -q "the workspace default" "$top/out" || fail "looked at default"

# Makes the workspace tmp/<name> on the commit.
workspace() { # <name> [<folder>]
  mkdir -p tmp
  jj workspace add --name "$1" -r "$commit" "tmp/${2:-$1}" &> "$top/out"
}
stays() { # <name> <why>
  [[ -e tmp/$1/.jj ]] || fail "$1 was removed"
  grep -q "^kept the workspace $1: .*$2" "$top/out" || fail "$1: another reason"
}
gone() { # <name>
  [[ ! -e tmp/$1 ]] || fail "$1 is still there"
  is "$(jj workspace list | grep "^$1:" || true)" "" "the workspace $1"
  grep -q "^removed the finished workspace $1," "$top/out" || fail "no line on $1"
}

new finished-workspaces private
as=(-c user.name=Test -c user.email=test@example.com)
# (jj ignores a submodule too.)
printf '%s\n' cli/haskeline .stack-work .build __pycache__ >> .git/info/exclude
git init -q cli/haskeline
touch cli/haskeline/file
git -C cli/haskeline add file
git -C cli/haskeline "${as[@]}" commit -q -m base
for each in finished edited above described stale ignored used opened copied \
  linked missing swapped module-same module-commit module-edited; do workspace "$each"; done
workspace odd "odd name"
mkdir local
jj workspace add --name lasting -r "$commit" local/lasting &> "$top/out"
jj workspace add --name elsewhere -r main tmp/elsewhere &> "$top/out"
mkdir -p tmp/finished/a/{.stack-work,.build,__pycache__} tmp/ignored/tmp
touch tmp/finished/a/{.stack-work,.build,__pycache__}/x tmp/ignored/tmp/notes
echo edit > tmp/edited/formalization/feature
(cd tmp/above && touch above && jj ci -m above) &> "$top/out"
(cd tmp/described && jj describe -m "a plan") &> "$top/out"
jj restore --from @- --into stale@ private &> "$top/out"
mv tmp/copied/.jj/repo tmp/missing tmp/swapped tmp/finished/a/.build/
cp -R .jj/repo tmp/copied/.jj/repo
mv tmp/linked tmp/moved
ln -s moved tmp/linked
jj workspace add --name other -r main tmp/other &> "$top/out"
mv tmp/other tmp/swapped
for each in same commit edited; do
  git clone -q cli/haskeline "tmp/module-$each/cli/haskeline"
done
git -C tmp/module-commit/cli/haskeline "${as[@]}" commit -q --allow-empty -m new
echo edit > tmp/module-edited/cli/haskeline/file
(cd tmp/used && exec sleep 600) & users=$!
sleep 600 < tmp/opened/formalization/öld & users+=" $!"
merge 0
kill $users
main_is base,feature, "priv: mine,,"
gone finished
gone module-same
gone lasting
[[ ! -e local/lasting ]] || fail "lasting is still there"
stays edited "not on main"
stays above "not on main: .* above"
stays described "not on main: .* a plan"
stays stale "jj status failed"
stays ignored "such as tmp/notes"
stays used "process ${users% *} uses it"
stays opened "process ${users#* } uses it"
stays copied "isn't that workspace"
stays linked "isn't that workspace"
stays swapped "isn't that workspace"
stays module-commit "commits of its own in cli/haskeline"
stays module-edited "changes in cli/haskeline"
[[ -e "tmp/odd name/.jj" ]] || fail "removed odd"
grep -q "^kept the workspace odd: unusual" "$top/out" || fail "odd: another reason"
grep -q "^kept the workspace missing: there is no" "$top/out" || fail "missing: another reason"
grep -q "^kept the workspace w: it isn't below" "$top/out" || fail "w: another reason"
[[ -e ../w/.jj && -e tmp/elsewhere/.jj ]] || fail "removed another"
! grep -qE "workspace (elsewhere|other|default|landing)" "$top/out" || fail "looked at others"

new finished-in-parts private
workspace parts
(cd tmp/parts && touch docs/more && jj ci -m more) &> "$top/out"
workspace kept
merge 0 --keep-workspaces
[[ -e tmp/kept/.jj ]] || fail "removed in spite of the option"
! grep -q "the workspace" "$top/out" || fail "looked in spite of the option"
commit=$(log -T commit_id -r parts@-)
merge 0
gone parts

new started-in-a-workspace private
workspace caller
workspace script
(cd tmp/caller && ../script/scripts/merge.sh "$commit") &> "$top/out" || fail "exit code"
stays caller "started there"
stays script "started there"

new failures-after-landing private
workspace finished
IN_LSOF='exit 1' merge 0
stays finished "lsof failed"
(cd tmp/finished && touch docs/more && jj ci -m more) &> "$top/out"
commit=$(log -T commit_id -r finished@-)
WHEN_FORGETTING='exit 1' merge 0
stays finished "jj can't forget it"
main_is base,feature,more, "priv: mine,,"

new unused-code
finds() { # <language> <line>
  commit unused bash -c 'echo "$2" > "docs/unused-$1"' - "$@"
}
merge 0
! grep -q "unused code" "$top/out" || fail "reported though there is nothing"
finds haskell "a.hs:1: error: nothing uses x"
merge 0
grep -q "^a.hs: nothing uses x" "$top/out" || fail "didn't report x"
finds haskell "a.hs:2: error: nothing uses x"$'\n'"a.hs:3: error: only tests use y"
merge 0
! grep -q "uses x" "$top/out" || fail "reported x again"
grep -q "^a.hs: only tests use y" "$top/out" || fail "didn't report y"
finds haskell "no index"
merge 0
grep -q "^can't tell what haskell code is unused: no index" "$top/out" || fail "says nothing"
finds haskell "a.hs:3: error: only tests use y"
merge 0
! grep -q "use y" "$top/out" || fail "forgot y meanwhile"

new dry-run private
merge 3 --dry-run
main_is base, "priv: mine,,"
merge 0
runs 1

new failures private
IN_SUITE='exit 1' merge 1
IN_SUITE='exit 0' merge 1 # ran no test
no_place
IN_LINE='echo "no line"; exit 1' merge 1
grep -q "no place: no line" "$top/out" || fail "another reason"
main_is base, "priv: mine,,"
merge 0
runs 3

new documents-arrive private
IN_SUITE="bash '$top/arrive' docs/other" merge 0
main_is base,arrived,feature, "priv: mine,,"
runs 1

new code-arrives private
IN_SUITE="bash '$top/arrive' formalization/other" merge 0
main_is base,arrived,feature, "priv: mine,,"
runs 2

new rename private
commit rename mv formalization/öld docs/new
merge 0
runs 1

new workspace-above-the-private-commit private
(cd ../w && jj new 'description(substring:"priv:")') &> "$top/out"
merge 1
grep -q "other workspaces are above" "$top/out" || fail "another reason"

new interrupted-in-a-suite private
# A part of it ends a second later than the rest.
IN_SUITE='(trap "sleep 1; exit" TERM; sleep 60 & wait) & sleep 1
  kill -TERM $PPID; sleep 60; touch "$RUNS.on"' merge 1
main_is base, "priv: mine,,"
merge 0

new interrupted-in-line private
IN_LINE='kill -TERM $PPID; sleep 60' merge 1
runs 0
no_place
merge 0

new killed-in-a-suite private
IN_SUITE='pgrep -f "$repo/.*/has-place" > "$RUNS.held"; kill -KILL $PPID; sleep 1
  pgrep -f "$repo/.*/has-place" | cmp - "$RUNS.held" && touch "$RUNS.kept"' merge 137
sleep 3
[[ -s $RUNS.held && -e $RUNS.kept ]] || fail "the suite went on without its place"
no_place
merge 0

new interrupted-while-landing private
WHEN_LANDING='kill -TERM $PPID; sleep 0.2' merge 0
main_is base,feature, "priv: mine,,"

new killed-before-landing private
WHEN_LANDING='kill -KILL $PPID; exit' merge 137
main_is base, "priv: mine,,"
merge 0
runs 1

new killed-after-landing private
WHEN_LANDING='"$REAL_JJ" "$@"; kill -KILL $PPID; exit' merge 137
commit next touch docs/next
merge 1
runs 1
grep -q "jj workspace update-stale" "$top/out" || fail "names no repair"
jj workspace update-stale &> "$top/out"
merge 0
main_is base,feature,next, "priv: mine,,"

new edit-while-preparing private
WHEN_PREPARING='[[ ! -s $RUNS ]] || echo late > "$repo/edit"' merge 0
is "$(cat edit)" late "the edit"
echo edit > edit
main_is base,feature, "priv: mine,,"
runs 1

new edit-while-landing private
WHEN_LANDING='echo late > "$repo/edit"' merge 0
versions=$(log -T 'commit_id ++ " "' -r 'divergent()')
is "$(wc -w <<< "$versions" | tr -d ' ')" 2 "versions"
for version in $versions; do
  grep -q "both versions:.*$version" "$top/out" || fail "doesn't name $version"
done

new main-moves-while-landing private
WHEN_LANDING="(bash '$top/arrive' docs/other)" merge 1
grep -q "BUT main ISN'T" "$top/out" || fail "another reason"

new landing-taken-back private
merge 3 --dry-run
before=$(jj op log --no-graph -n 1 -T id)
merge 0
jj op restore "$before" &> "$top/out"
original=$commit
commit next touch docs/next
merge 0
main_is base,next, "priv: mine,,"
is "$(titles "$original & ::visible_heads()")" feature, "original of what was undone"

new reading-list private
list="Update the reading list"
commit rule touch docs/rule
merge 3 --dry-run
main_is base, "priv: mine,,"
merge 0
main_is "base,rule,$list," "priv: mine,,"
is "$(cat docs/reading-list/README.md)" rule "the list"
is "$(jj diff -r main --name-only)" docs/reading-list/README.md "files of the list"
commit other touch docs/other
merge 0
main_is "base,rule,$list,other," "priv: mine,,"
bash "$top/arrive" docs/rule-by-hand &> "$top/out"
commit next touch docs/next
merge 0
main_is "base,rule,$list,other,arrived,next,$list," "priv: mine,,"
is "$(cat docs/reading-list/README.md)" "rule rule-by-hand" "the next list"

new rule-arrives private
IN_SUITE="bash '$top/arrive' docs/rule" merge 0
main_is "base,arrived,feature,$list," "priv: mine,,"
runs 1

new main-moves-after-the-list private
commit rule touch docs/rule formalization/feature
WHEN_LISTED="(bash '$top/arrive' docs/other)" merge 0
main_is "base,arrived,rule,$list," "priv: mine,,"
is "$(titles "description(substring:'$list')")" "$list," "lists"
runs 1

new unreadable-test private
commit unreadable touch docs/rule-unreadable
merge 1
grep -q "docs/rule-unreadable:1: error" "$top/out" || fail "another reason"
runs 0

new list-by-hand private
mkdir ../w/docs/reading-list
commit by-hand touch docs/reading-list/README.md
merge 1
grep -q "only this script writes" "$top/out" || fail "another reason"

echo "all passed"
