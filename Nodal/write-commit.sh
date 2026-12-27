#!/usr/bin/env bash
# Writes the newest commit that the app has in common with `main` into the file $1: its first
# 8 digits, with a `+` after them if the files that go into the app differ from it. A private
# commit above `main` can get a new hash at any time, and then nobody finds it. Without a
# `main` it is the commit that is checked out. Fails, and leaves no file, if no repository
# has the project. A build phase of the app and of its sync service runs this, with the paths that it
# reads as the phase's inputs, since Xcode's sandbox hides the others.
set -euo pipefail

output=$1
rm -f "$output"
cd "$(dirname "$0")"

# Without locks, since a build must not get in the way of other uses of the repository.
git=(git --no-optional-locks)
# (A copy in a directory of another repository isn't tracked there.)
"${git[@]}" ls-files --error-unmatch Nodal.xcodeproj/project.pbxproj > /dev/null
commit=$("${git[@]}" merge-base HEAD refs/heads/main 2> /dev/null \
    || "${git[@]}" rev-parse HEAD)
sources=(Nodal graph-syncd GraphKit/Package.swift GraphKit/Sources ../shared)
# (git warns of the directories beside these, which the sandbox hides.)
changed=$("${git[@]}" diff --name-only "$commit" -- "${sources[@]}" 2> /dev/null)
changed+=$("${git[@]}" ls-files --others --exclude-standard -- "${sources[@]}" 2> /dev/null)
echo "${commit:0:8}${changed:++}" > "$output"
