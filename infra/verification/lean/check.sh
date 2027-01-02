#!/bin/sh
# Optional proof checker; no dependency from the compiler or runtime.
set -eu
cd "$(dirname "$0")"
lean_bin=${LEAN:-lean}
version=$("$lean_bin" --version)
case "$version" in
  'Lean (version 4.33.1,'*) ;;
  *) printf '%s\n' "Expected pinned Lean 4.33.1; found $version" >&2; exit 1 ;;
esac
printf '%s\n' "$version"
"$lean_bin" ExactCover.lean
