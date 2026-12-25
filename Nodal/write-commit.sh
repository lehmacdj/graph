#!/usr/bin/env bash
# Writes the commit that the app is built from into the file $1: its first 8 digits, with a `+`
# after them if the files that go into the app differ from it. Fails, and leaves no file, if
# no repository has the project. A build phase of the app runs this, with the paths that it
# reads as the phase's inputs, since Xcode's sandbox hides the others.
set -euo pipefail

output=$1
rm -f "$output"
cd "$(dirname "$0")"

# Without locks, since a build must not get in the way of other uses of the repository.
git=(git --no-optional-locks)
# (A copy in a directory of another repository isn't tracked there.)
"${git[@]}" ls-files --error-unmatch Nodal.xcodeproj/project.pbxproj > /dev/null
commit=$("${git[@]}" rev-parse HEAD)
# (git warns of the directories beside these, which the sandbox hides.)
changed=$("${git[@]}" status --porcelain -- \
    Nodal GraphKit/Package.swift GraphKit/Sources ../shared 2> /dev/null)
echo "${commit:0:8}${changed:++}" > "$output"
