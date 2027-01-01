#!/usr/bin/env bash
# Installs the working copy: ge and Nodal with its sync service on this Mac, and with
# --iphone also Nodal on the iPhones that this Mac can reach.
#
#     scripts/install.sh [--iphone]
#
# Everything is built first, so a failed build changes nothing, and Ctrl-C is safe at
# any time: it is ignored while Nodal and its service are exchanged. All data stays,
# and a sync service that is off stays off.
set -euo pipefail

app=/Applications/Nodal.app
label=io.github.lehmacdj.graph-syncd
service=gui/$(id -u)/$label
sources=(cli Nodal shared) # what the programs are made of
here=$(cd "$(dirname "${BASH_SOURCE[0]:-$0}")" && pwd -P)
repo=$(dirname "$here")
work=$repo/tmp/install
version='' staging='' failed='' installed='' left=''

say() { printf '%s\n' "$*"; }
stop() {
  printf '\ninstall.sh: %s\n' "$*" >&2
  exit 1
}
todo() { left+="  - $*"$'\n'; }
done_with() { installed+=$(printf '  %-13s %s' "$1" "$2")$'\n'; }
needs() {
  local each
  for each in "$@"; do
    command -v "$each" > /dev/null || stop "this needs $each, which isn't installed"
  done
}

# wait_for <half seconds> <command>...: whether the command succeeds in that time
wait_for() {
  local tries=$1
  shift
  until "$@"; do
    (( tries > 0 )) || return 1
    tries=$((tries - 1))
    sleep 0.5
  done
}

# Stops if what is installed must not or can't be replaced. It opens a file of the app
# for writing, without writing, so that macOS asks for the permission before the builds.
check_app() { # before | after: the builds
  local reason
  if [[ ! -e $app && ! -L $app ]]; then
    [[ -w $(dirname "$app") ]] \
      || stop "you may not write to $(dirname "$app"), which takes an administrator"
    return 0
  fi
  [[ ! -L $app && $(plutil -extract CFBundleIdentifier raw "$app/Contents/Info.plist" 2> /dev/null) \
    == io.github.lehmacdj.view ]] || stop "$app isn't Nodal. Look what it is, and move it away."
  reason=$( { : >> "$app/Contents/Info.plist"; } 2>&1) && return 0
  [[ $reason != *'not permitted'* ]] || stop "macOS doesn't let this terminal change apps." \
    "Allow it in System Settings > Privacy & Security > App Management, and run this again."
  [[ $1 == before ]] || stop "all is built, but you may not change $app, maybe since it came" \
    "from TestFlight (${reason##*: }). Put it into the Trash in Finder, which keeps its data," \
    "and run this again, which takes a minute now. Nothing was installed."
}

# ---- building

# Writes its input to the log, and keeps the newest step of stack in one line of the
# terminal.
log_with_progress() { # <log>
  perl -e '
    use strict;
    my ($path, $columns) = @ARGV;
    open my $log, ">", $path or die "$path: $!\n";
    $log->autoflush;
    STDOUT->autoflush;
    while (<STDIN>) {
      print $log $_;
      next unless /^(\S+ *> (\[|build|configure|download)|slot\.py: waiting)/;
      chomp;
      print "\r\e[K", substr("  $_", 0, $columns - 1);
    }
    print "\r\e[K";' "$1" "$(tput cols 2> /dev/null || echo 80)"
}

# build <name> <directory> <command>...
build() {
  local name=$1 directory=$repo/$2 log=$work/$1.log started=$SECONDS code=0
  shift 2
  say "Building $name (all of its output: tmp/install/$name.log)"
  run() { (cd "$directory" && exec "$here/slot.py" build "$@") 2>&1 < /dev/null; }
  # Not for xcodebuild, whose helpers can outlive it and would keep the pipe open
  if [[ $name == ge && -t 1 ]]; then
    run "$@" | log_with_progress "$log" || code=$?
  else
    run "$@" > "$log" || code=$?
  fi
  if (( code == 0 )); then
    say "  took $((SECONDS - started)) s"
    return
  fi
  { grep -aE -A 3 '(^|[ :])error:|errSec' "$log" || tail -n 15 "$log"; } | sed -n 1,30p >&2
  if grep -aqE 'errSec|User interaction is not allowed' "$log"; then
    stop "$name couldn't be signed, since macOS didn't let codesign use the signing key." \
      "Run this in a terminal on the Mac itself, not over ssh, and answer" \
      "\"Always Allow\" when macOS asks. Nothing was installed."
  elif grep -aqE 'No Accounts|No profiles for|provisioning profile|No signing certificate' "$log"; then
    stop "$name couldn't be signed. Sign in with your Apple Account in Xcode > Settings >" \
      "Accounts, and look at Signing & Capabilities of the project. Nothing was installed."
  fi
  stop "$name doesn't build (all of it: $log). Nothing was installed."
}

# build_app <name> <destination>
build_app() {
  build "$1" Nodal xcodebuild build -project Nodal.xcodeproj -scheme Nodal \
    -configuration Release -destination "$2" -derivedDataPath "$work/dd" \
    -allowProvisioningUpdates
}

# What a provisioning profile says, as a property list.
read_profile() { security cms -D -i "$1" 2> /dev/null; } # <profile>

# macOS ends an app at its start if the profile doesn't name this Mac.
check_app_for_this_mac() { # <app>
  local id each profile
  codesign --verify --deep --strict "$1" || stop "the signature of $1 is broken. Nothing was installed."
  id=$(system_profiler SPHardwareDataType | sed -n 's/^ *Provisioning UDID: //p')
  for each in "$1" "$1/Contents/Helpers/graph-syncd.app"; do
    # if not, say_validity says it
    profile=$(read_profile "$each/Contents/embedded.provisionprofile") || continue
    plutil -extract ProvisionedDevices json -o - - <<< "$profile" | grep -F "\"$id\"" > /dev/null \
      || stop "this Mac isn't registered with your developer account, so macOS wouldn't" \
        "start $(basename "$each"). Choose Nodal and \"My Mac\" in Xcode, press \"Register" \
        "Device\" under Signing & Capabilities, and run this again. Nothing was installed."
  done
}

# Says until when programs start, which is as long as each of their profiles is valid.
say_validity() { # <what> <profile>...
  local what=$1 profile date end id days first='' until='' first_id=''
  shift
  for profile in "$@"; do
    if profile=$(read_profile "$profile") \
      && date=$(plutil -extract ExpirationDate raw -o - - <<< "$profile" 2> /dev/null) \
      && end=$(date -ju -f %Y-%m-%dT%H:%M:%SZ "$date" +%s 2> /dev/null); then
      [[ $first ]] && (( first <= end )) && continue
      id=$(plutil -extract UUID raw -o - - <<< "$profile" 2> /dev/null) || id=''
      first=$end until=${date%T*} first_id=$id
    else
      done_with 'valid until' "not known for $what: a provisioning profile is missing or can't be read"
      todo "See that $what starts. If not, look at Signing & Capabilities of the project in Xcode."
      return 0
    fi
  done
  done_with 'valid until' "$until: $what, by its provisioning profile"
  days=$(((first - $(date +%s)) / 86400))
  (( days < 30 )) || return 0
  todo "$what stops starting on $until, in $days days, when its provisioning profile ends. For a" \
    "new profile, put ${first_id:-its file}.* from ~/Library/Developer/Xcode/UserData/Provisioning" \
    "Profiles into the Trash, and run this again. Don't delete Nodal: that deletes the graphs on" \
    "an iPhone."
}

# ---- installing on the Mac

# The processes that run this very file: not a copy elsewhere, nor an old one of the same
# name. (ps only knows what a process was called at its start.)
pids_of() { lsof -wt "$1" 2> /dev/null || true; } # <executable>
nodal_runs() { [[ $(pids_of "$app/Contents/MacOS/Nodal") ]]; }

# It isn't quit from here, since that can lose edits that wait to be written.
wait_until_quit() {
  nodal_runs || return 0
  say "All is built. Quit Nodal, but not while it says \"Keep the app open\" at the bottom." \
    "This goes on by itself then."
  while nodal_runs; do sleep 0.5; done
}

# Puts the new app beside the installed one, since only a rename on one disk is one step.
stage_app() { # <new app>
  staging=$(mktemp -d "$(dirname "$app")/.Nodal-install.XXXXXX") \
    || stop "can't write to $(dirname "$app"). Nothing was installed."
  if ! ditto "$1" "$staging/Nodal.app" \
    || ! codesign --verify --deep --strict "$staging/Nodal.app"; then
    stop "can't copy Nodal to $(dirname "$app"). Nothing was installed."
  fi
}

# Exchanges the names of the installed and the new app in one step. If none is installed,
# the new one gets the name only if that is still free.
exchange_apps() {
  python3 -c '
import ctypes, os, sys
RENAME_SWAP, RENAME_EXCL = 2, 4  # <sys/stdio.h>
new, installed = map(os.fsencode, sys.argv[1:])
flag = RENAME_SWAP if os.path.lexists(installed) else RENAME_EXCL
libc = ctypes.CDLL(None, use_errno=True)
if libc.renamex_np(new, installed, ctypes.c_uint(flag)):
    sys.exit(os.strerror(ctypes.get_errno()))' "$staging/Nodal.app" "$app"
}

# Deletes what is beside the installed app: the old one, or a new one that didn't get there.
drop_staged() {
  [[ $staging == /*/.Nodal-install.?????? && -d $staging ]] || return 0
  if ! (cd "$staging" && rm -rf ./Nodal.app) || ! rmdir "$staging"; then
    todo "Delete $staging in Finder (Cmd-Shift-. shows it). It has a copy of Nodal that isn't needed."
  fi
  staging=''
}

install_ge() { # <new ge> <directory>
  mkdir -p "$2"
  # a program that runs keeps its file, and nobody sees half of one
  cp "$1" "$2/.ge.new" && mv -f "$2/.ge.new" "$2/ge"
}

# ---- the sync service

service_pid() {
  { launchctl list "$label" 2> /dev/null || true; } | sed -n 's/^.*"PID" = \([0-9]*\);$/\1/p'
}
is_gone() { ! ps -p "$1" > /dev/null; } # <pid>
runs_anew() { # <pid of the old one>
  local pid
  pid=$(service_pid)
  [[ $pid && $pid != "$1" ]] \
    && pids_of "$app/Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd" | grep -Fx "$pid" > /dev/null
}

# If the service is on, lets the new version run. ServiceManagement/SMAppService.h asks
# for registering again after an update, which only the app itself can do. Its
# "killed" may leave no time for the last upload, so the old one is asked to stop first.
renew_service() {
  local old text loaded=0 code=0
  launchctl print "$service" > /dev/null 2>&1 || loaded=$?
  old=$(service_pid)
  if [[ $old ]]; then
    say "Stopping the old sync service, which can take 20 seconds for its last upload"
    # launchd starts another one at once, which the renewal ends. Whatever that one has
    # begun, the next goes on with.
    launchctl kill SIGTERM "$service" || true
    wait_for 50 is_gone "$old" || true
  fi
  # perl ends it if macOS doesn't answer
  text=$(perl -e 'alarm shift; exec @ARGV' 60 \
    "$app/Contents/MacOS/Nodal" renew-sync-service 2> "$work/service.log") || code=$?
  if (( code == 0 )); then
    # launchd doesn't start a service twice within 10 seconds (ThrottleInterval)
    if wait_for 40 runs_anew "$old" && sleep 3 && runs_anew "$old"; then
      done_with 'sync service' 'runs the new version'
      return
    fi
    text="registered, but it doesn't run"
  elif (( code == 3 && loaded == 113 )); then # launchd doesn't have it either
    done_with 'sync service' "$text"
    return
  fi
  failed=1
  done_with 'sync service' "NOT RENEWED: ${text:-"Nodal didn't answer, or not within a minute (exit $code, tmp/install/service.log)"}"
  todo "Until the sync service runs, nothing syncs on this Mac. Open the sync settings of a graph" \
    "in Nodal, and turn it on under \"Sync service\" (off and on again, if it is on)." \
    "\`launchctl print $service\` says what macOS knows of it."
}

# ---- iPhones

# Reads what devicectl knows: a line "<state> <id> <name>" for each paired iPhone.
paired_iphones() {
  python3 -c '
import json, sys
for device in json.load(sys.stdin)["result"]["devices"]:
    of = device.get("properties") or {}
    hardware, connection, state = (of.get(key) or {} for key in ("hardware", "connection", "state"))
    name = state.get("name", "a device without a name")
    facts = [hardware.get("productFamily"), hardware.get("fidelity"), connection.get("pairingState"),
             connection.get("state"), device.get("identifier")]
    if any(fact not in (None, wanted) for fact, wanted in zip(facts, ("iPhone", "physical", "paired"))):
        continue
    if None in facts:
        print(f"Skipped {name}, of which Xcode knows too little", file=sys.stderr)
    else:
        print(*facts[3:], name)'
}

install_on_iphones() { # <app>
  local list state id name log=$work/iphone.log has_new=''
  if ! list=$(xcrun devicectl list devices --json-output - 2> "$log") \
    || ! list=$(paired_iphones <<< "$list"); then
    failed=1
    done_with iPhone "not installed: Xcode can't say which iPhones there are"
    todo "See $log, and run this again with --iphone."
    return
  fi
  if [[ -z $list ]]; then
    done_with iPhone 'none is paired with this Mac'
    todo "For the iPhone, connect it with a cable, tap \"Trust\" on it, and run this again with --iphone."
    return
  fi
  while read -r state id name; do
    if [[ $state == unavailable ]]; then
      done_with "$name" 'not installed: not reachable'
      todo "For $name, unlock it, connect it or put it on the same Wi-Fi, and run this again with --iphone."
      continue
    fi
    say "Installing on $name"
    # over the installed one, which keeps its data
    if xcrun devicectl device install app --device "$id" "$1" > "$log" 2>&1 < /dev/null; then
      done_with "$name" Nodal
      has_new=1
    else
      failed=1
      grep -aE -A 8 'ERROR|error' "$log" >&2 || tail -n 10 "$log" >&2
      done_with "$name" 'not installed: see the error above'
      if grep -qiE 'application-?identifier' "$log"; then
        todo "The Nodal on $name is signed for another developer team or in another way, so it" \
          "can't be replaced. DON'T DELETE it there: that deletes its graphs too. Compare the team" \
          "under Signing & Capabilities in Xcode with that of the installed one."
        continue
      fi
      todo "For $name, unlock it, and see that Developer Mode is on (Settings > Privacy & Security)." \
        "If it was never used with Xcode, run Nodal on it from there once. Then run this again with" \
        "--iphone."
    fi
  done <<< "$list"
  [[ -z $has_new ]] || say_validity 'Nodal on iPhones' "$1/embedded.mobileprovision"
}

# ----

j() { jj --no-pager --color never -R "$repo" "$@"; }
# What write-commit.sh writes into the apps, but for all sources.
version() {
  local commit
  commit=$(j log --no-graph -r 'heads(::@ & ::main)' -T commit_id)
  printf '%s' "${commit:0:8}"
  [[ -z $(cd "$repo" && j diff --from "$commit" --name-only "${sources[@]}") ]] || printf +
}

finish() {
  local code=$?
  trap - EXIT
  drop_staged
  [[ -z $installed ]] || printf '\nVersion %s of %s:\n%s' "$version" "$repo" "$installed"
  [[ -z $left ]] || printf '\nLeft to do:\n%s' "$left"
  exit "$code"
}

main() {
  local snapshot changed ge_dir iphone='' products=$work/dd/Build/Products
  [[ ${1:-} != --iphone ]] || { iphone=1; shift; }
  (( $# == 0 )) || { sed -n '2,/^set /{/^set /d;s/^# \{0,1\}//;p;}' "$0" >&2; exit 64; }
  [[ $(uname) == Darwin ]] || stop "this needs macOS"
  needs jj stack python3 xcrun
  xcodebuild -version > /dev/null || stop "this needs Xcode"
  [[ -e $repo/cli/haskeline/haskeline.cabal ]] \
    || stop "cli/haskeline is missing. Run \`git submodule update --init\` in $repo"
  mkdir -p "$work" ~/.cache/graph-slots
  exec 9>> ~/.cache/graph-slots/install # of all checkouts, since they install to the same places
  lockf -s -t 0 9 || stop "another install.sh runs"
  trap finish EXIT
  trap 'stop interrupted' INT TERM HUP
  check_app before
  [[ -z $iphone ]] || say "Installing on an iPhone ends Nodal there. Don't leave it while it says \"Keep the app open\"."

  version=$(version) || stop "jj can't say which version this is"
  snapshot=$(j log --no-graph -r @ -T commit_id)
  build ge cli stack build graph:exe:ge --copy-bins --local-bin-path "$work/bin"
  build_app nodal-mac 'generic/platform=macOS,variant=Mac Catalyst'
  [[ -z $iphone ]] || build_app nodal-iphone generic/platform=iOS
  changed=$(cd "$repo" && j diff --from "$snapshot" --name-only "${sources[@]}")
  [[ -z $changed ]] || stop "these files changed during the build, so the programs may not fit" \
    "together. Run this again, which builds only what changed. Nothing was installed."$'\n'"$changed"
  check_app_for_this_mac "$products/Release-maccatalyst/Nodal.app"

  ge_dir=$(cd "$repo/cli" && stack path --local-bin)
  stage_app "$products/Release-maccatalyst/Nodal.app"
  wait_until_quit
  check_app after
  # A service that is stopped or not registered would stay so. The programs started here
  # ignore these signals too.
  trap '' INT TERM HUP
  exchange_apps || stop "can't replace $app. If macOS says \"not permitted\", allow this terminal in" \
    "System Settings > Privacy & Security > App Management. Nothing was installed."
  done_with Nodal "$app"
  say_validity 'Nodal on this Mac' "$app/Contents/embedded.provisionprofile" \
    "$app/Contents/Helpers/graph-syncd.app/Contents/embedded.provisionprofile"
  if install_ge "$work/bin/ge" "$ge_dir"; then
    done_with ge "$ge_dir/ge"
  else
    failed=1
    done_with ge "not installed: can't write to $ge_dir"
  fi
  renew_service
  drop_staged
  trap 'stop interrupted' INT TERM HUP
  if [[ $iphone ]]; then
    install_on_iphones "$products/Release-iphoneos/Nodal.app"
  else
    done_with iPhone 'left alone: scripts/install.sh --iphone installs there too'
  fi
  [[ -z $failed ]]
}

if [[ ${BASH_SOURCE[0]:-$0} == "$0" ]]; then main "$@"; exit; fi
