#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Check out Zephyr at a pinned revision outside this repository and build its own
# solver-comparison adapter. Zephyr is GPL-3.0-or-later; nothing from it is copied here.
set -euo pipefail

if [[ $# != 1 ]]; then
    printf 'Usage: %s BENCHMARK_DIRECTORY\n' "$0" >&2
    exit 2
fi

repository=${ZEPHYR_REPOSITORY:-https://github.com/chrislupp/Zephyr.git}
revision=${ZEPHYR_REVISION:-4416935dfd66ee27ea05bcc69ca951f9bb48a8f4}
benchmark=$(realpath -m -- "$1")
checkout="$benchmark/Zephyr"
mkdir -p "$benchmark"

if [[ ! -e "$checkout" ]]; then
    staging=$(mktemp -d "$benchmark/.Zephyr.XXXXXX")
    trap 'if [[ -d "$staging" ]]; then rm -r --one-file-system -- "$staging"; fi' EXIT
    git init -q "$staging"
    git -C "$staging" remote add origin "$repository"
    git -C "$staging" fetch -q --depth 1 origin "$revision"
    git -C "$staging" checkout -q --detach "$revision"
    mv -T --no-clobber -- "$staging" "$checkout"
fi

if [[ "$(git -C "$checkout" rev-parse HEAD)" != "$revision" ]] ||
   [[ -n "$(git -C "$checkout" status --porcelain --untracked-files=no)" ]]; then
    printf 'Expected a clean Zephyr checkout at %s in %s\n' "$revision" "$checkout" >&2
    exit 1
fi

# The adapter pins its own toolchain (rust-toolchain.toml) and builds serially,
# without Zephyr's `parallel` feature, as in Zephyr's own comparison.
adapter="$checkout/benchmarks/solver-comparison/zephyr"
CARGO_TARGET_DIR="$benchmark/target" cargo build --release --quiet --manifest-path "$adapter/Cargo.toml"
printf '%s\n' "$benchmark/target/release/zephyr-solver-comparison"
