#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
set -euo pipefail

if [[ $# != 1 ]]; then
    printf 'Usage: %s BENCHMARK_DIRECTORY\n' "$0" >&2
    exit 2
fi

script_dir=$(cd -- "$(dirname -- "$0")" && pwd)
revision=010de94a81ef92e822404dd8467a87a68df564e1
benchmark=$(realpath -m -- "$1")
checkout="$benchmark/OpenJFEM"
mkdir -p "$benchmark"

if [[ ! -e "$checkout" ]]; then
    staging=$(mktemp -d "$benchmark/.OpenJFEM.XXXXXX")
    trap 'if [[ -d "$staging" ]]; then rm -r --one-file-system -- "$staging"; fi' EXIT
    git init -q "$staging"
    git -C "$staging" remote add origin https://github.com/flt-acdesign/OpenJFEM_2026_12_08.git
    git -C "$staging" config remote.origin.promisor true
    git -C "$staging" config remote.origin.partialclonefilter blob:none
    git -C "$staging" sparse-checkout set src APPS/JFEM-Boxer validation/cases/ACA01 \
        utils/examples/precompile utils/julia_tools
    git -C "$staging" fetch --depth 1 --filter=blob:none origin "$revision"
    git -C "$staging" checkout --detach "$revision"
    mv -T --no-clobber -- "$staging" "$checkout"
fi

if [[ "$(git -C "$checkout" rev-parse HEAD)" != "$revision" ]] ||
   [[ -n "$(git -C "$checkout" status --porcelain --untracked-files=no)" ]]; then
    printf 'Expected a clean OpenJFEM checkout at %s in %s\n' "$revision" "$checkout" >&2
    exit 1
fi

(cd -- "$checkout" && sha256sum --check "$script_dir/openjfem-inputs.sha256")

export JULIA_DEPOT_PATH="$benchmark/depot"
export JULIA_PKG_PRECOMPILE_AUTO=0
export JULIA_NUM_PRECOMPILE_TASKS="${JULIA_NUM_PRECOMPILE_TASKS:-2}"
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
julia --startup-file=no --threads=1 --gcthreads=1 --project="$checkout" -e '
    VERSION == v"1.13.1" || error("Use Julia 1.13.1 from the benchmark Nix shell")
    using Pkg
    Pkg.instantiate(; julia_version_strict=true)
    using OpenJFEM
'
git -C "$checkout" diff --exit-code -- Project.toml Manifest.toml
