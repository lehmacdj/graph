#!/usr/bin/env bash
# Runs a command with its temporary files on a disk in memory of its own:
#
#   scripts/on-ram-disk.sh swift test
#
# On the normal disk each write that makes a file longer waits while any
# program flushes the disk (F_FULLFSYNC), so test suites slow each other down.
# The disk takes at most RAM_DISK_SIZE (4g) of memory and is removed at the
# end, also after Ctrl-C, SIGTERM and SIGHUP. The command gets no input, and
# doesn't run if temporary files would go elsewhere.
#
# Only `kill -9` of this script leaves the disk, and the command running.
# `diskutil list` then shows a volume ram-disk-of-<the script's process id>, and
# `diskutil eject force <its identifier>` removes it. That takes the disk from a
# running script too: do it only if `ps -p <that id>` finds none. If the script
# was still making the disk, it is a disk image of that size without a volume:
# remove one only if no on-ram-disk.sh runs and you know that it is yours. An
# empty directory stays.
set -euo pipefail

if (( $# == 0 )); then
  echo "usage: [RAM_DISK_SIZE=4g] $0 <command> [<argument>...]" >&2
  exit 2
fi
size=${RAM_DISK_SIZE:-4g}
temporary=$(getconf DARWIN_USER_TEMP_DIR)
directory=''
disk='' volume='' signal='' total='' least=''

say() { echo "on-ram-disk: $*" >&2 || true; }

# Becomes the given command, in a session of its own: Ctrl-C and a closing
# terminal don't reach it. They would stop diskutil halfway, even where they are
# ignored, and leave a disk that nobody knows.
apart() {
  exec perl -MPOSIX -e 'setsid; $SIG{INT} = $SIG{QUIT} = "DEFAULT";
    exec { $ARGV[0] } @ARGV or print STDERR "$ARGV[0]: $!\n"; exit 127' "$@"
}

clean_up() {
  trap '' INT TERM HUP
  # The number of a disk that the command ejected can be another's by now.
  if [[ -n $volume \
    && $(apart diskutil info "$volume") != *" $label"$'\n'* ]]; then
    say "$disk no longer has the volume $label, so it isn't removed"
  elif [[ -n $disk ]]; then
    (apart diskutil eject force "$disk") > /dev/null \
      || say "$disk is still there; remove it with: diskutil eject force $disk"
  fi
  [[ -z $directory ]] || rmdir "$directory" || true
}

# Keeps the least free space that it found, and the size with it, in KB.
measure() {
  local all free
  read -r _ all _ free _ < <(df -k "$directory" | tail -1) || return 0
  [[ -n $least ]] && (( least <= free )) || total=$all least=$free
}

for each in INT TERM HUP; do trap "signal=$each" "$each"; done
trap : PIPE # what `say` writes to a closed pipe mustn't end the clean-up
trap clean_up EXIT

# Numbers that are used again, since macOS makes a directory for caches of each
# name, which can't be removed.
for number in {1..99}; do
  name=ram-disk-$number
  if mkdir "$temporary$name" 2> /dev/null; then
    directory=$temporary$name
    break
  fi
done
if [[ -z $directory ]]; then
  say "can't make a directory in $temporary"
  exit 1
fi

label=ram-disk-of-$$
disk=$(apart diskutil image attach --noMount "ram://$size")
disk=${disk%%[[:space:]]*}
container=$(apart diskutil apfs createContainer "$disk")
container=${container##*Disk from APFS operation: }
container=${container%%[[:space:]]*}
# Owners count here as on the normal disk: `hdiutil attach -mountpoint` checks
# them. A volume that diskutil makes would then belong to root.
(apart newfs_apfs -A -v "$label" "$container") > /dev/null
(apart diskutil mount nobrowse -mountOptions owners -mountPoint "$directory" \
  "${container}s1") > /dev/null
volume=${container}s1

# Foundation asks the system for the temporary directory, not TMPDIR, and the
# system appends this suffix. Apple doesn't document it, so ask as Foundation
# does (65537 is _CS_DARWIN_USER_TEMP_DIR; getconf ignores the suffix).
export TMPDIR=$directory/ DIRHELPER_USER_DIR_SUFFIX=$name
used=$(apart /usr/bin/python3 -I -c 'import os; print(os.confstr(65537))') \
  || used="an unknown place, since python3 failed"
[[ -z $signal ]] || exit $((128 + $(kill -l "$signal")))
if [[ $used != "$TMPDIR" ]]; then
  say "didn't run the command: its temporary files would go to $used"
  exit 1
fi

apart "$@" < /dev/null &
command=$!

waited=0
while kill -0 "$command" 2> /dev/null \
  || { [[ -n $signal ]] && kill -0 -- "-$command" 2> /dev/null; }; do
  if [[ -n $signal ]]; then
    case $((waited++)) in
      0) kill -s "$signal" -- "-$command" 2> /dev/null || true ;;
      20) kill -s KILL -- "-$command" 2> /dev/null || true ;;
    esac
  fi
  measure
  sleep 0.5 || true
done
measure
status=0
wait "$command" || status=$?
if (( status != 0 && least < total / 20 )); then
  say "the disk of $size was full or nearly so ($((least / 1000)) MB left)," \
    "so \"No space left on device\" or \"disk is full\" may come from that." \
    "RAM_DISK_SIZE=8g makes it larger."
fi
exit "$status"