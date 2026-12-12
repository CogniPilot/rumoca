#!/usr/bin/env bash
# Link a shared Nix output that the producer job built, from the store path it
# recorded beside the output's closure (target/nix-cache/<name>.out-path).
# Nothing is evaluated, so nothing is fetched: after the closure is imported the
# path must be valid in the store, or this step fails here, naming the output.
set -euo pipefail

if [[ $# -ne 2 ]]; then
  echo "usage: $0 <output-name> <link>" >&2
  exit 2
fi
name=$1
link=$2
record="target/nix-cache/$name.out-path"

if [[ ! -s "$record" ]]; then
  echo "no recorded store path for $name ($record is missing or empty)" >&2
  exit 1
fi
path=$(<"$record")
if [[ "$path" != /nix/store/* ]]; then
  echo "the recorded path for $name is not a store path: $path" >&2
  exit 1
fi
if ! nix-store --check-validity "$path" 2>/dev/null; then
  echo "$name: $path is not in the store after importing its closure" >&2
  exit 1
fi
ln -sfn "$path" "$link"
