#!/usr/bin/env bash
# Build the server in Release and copy the output to <dest>/<label>, so a later
# A/B run compares fixed builds even while the working tree keeps changing.
#
#   perf/build-snapshot.sh <label> <dest> [source-tree]
#
# source-tree defaults to this checkout; point it at a git worktree to build a
# baseline from another commit.
set -euo pipefail

label="$1"
dest="$2"
tree="${3:-$(cd "$(dirname "$0")/.." && pwd)}"

dotnet build "$tree/src/CSharpLanguageServer" -c Release --nologo -v quiet
out="$tree/src/CSharpLanguageServer/bin/Release/net11.0"
rm -rf "${dest:?}/$label"
mkdir -p "$dest"
cp -r "$out" "$dest/$label"
git -C "$tree" rev-parse HEAD > "$dest/$label/SOURCE_COMMIT"
git -C "$tree" diff HEAD > "$dest/$label/SOURCE_DIFF.patch"
echo "$dest/$label"
