#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
# Provision the two external learners outside the checkout. The MicroDuck
# comparison uses the flat walking rig from the lock revision.
set -euo pipefail
refs=$1
offline=$2
learner=$3
toolkit=$4
bench=$PWD/examples/benchmarks
mkdir -p "$refs"
cd "$refs"

online() {
    if [[ $offline != online ]]; then
        printf 'Offline PPO setup missing %s under %s\n' "$1" "$PWD" >&2
        exit 1
    fi
}

# Each preparer runs in its own subshell. A failed download leaves only
# its private work directory to clean up, never a published dependency.
stage() {
    online "$1"
    tmp=$(mktemp -d "$PWD/$(dirname "$1")/.ppo.XXXXXXXX")
    trap 'rm -rf -- "$tmp"' EXIT
}

# A legacy incomplete installation stays available for inspection. Do
# this only after checking its contents and preparing its replacement.
preserve() {
    local old
    if [[ -e $1 || -L $1 ]]; then
        [[ -d $1 && ! -L $1 ]] || return 1
        old=$(mktemp -d "$1.incomplete.XXXXXXXX")
        mv -T -- "$1" "$old/original"
        printf 'Preserved incomplete %s in %s\n' "$1" "$old" >&2
    fi
}

install_checkout() (
    local dir=$1 repo=$2 sha=$3
    stage "$dir"
    if [[ -e $dir || -L $dir ]]; then
        # Previously git init preceded the network fetch. Recover only
        # an unborn repository with no refs and no working files.
        [[ -d $dir/.git && ! -L $dir ]]
        git -C "$dir" rev-parse --git-dir >/dev/null
        [[ -z $(git -C "$dir" for-each-ref --count=1) ]]
        [[ -z $(find "$dir" -mindepth 1 -maxdepth 1 ! -name .git -print -quit) ]]
    fi
    git init -q "$tmp"
    git -C "$tmp" fetch --depth=1 "https://github.com/$repo.git" "$sha"
    GIT_LFS_SKIP_SMUDGE=1 git -C "$tmp" checkout --detach -q FETCH_HEAD
    [[ $(git -C "$tmp" rev-parse HEAD) == "$sha" ]]
    preserve "$dir"
    mv -T -- "$tmp" "$dir"
)

learner_ready() {
    local dir=$1 site=$1/lib/python3.12/site-packages
    [[ -x $dir/bin/python && -f $site/torch/__init__.py ]] || return 1
    if [[ $learner == microduck ]]; then
        [[ -f $site/mjlab_microduck.pth && -f $site/mjlab/sim/sim.py ]]
    else
        [[ -f $site/nvidia/cu13/lib/libcublasLt.so.13 && -f $site/nvidia/cu13/include/curand_kernel.h ]]
    fi
}

# Editable packages and interpreter scripts use absolute paths. Keep the
# environment at its creation path and publish the link only after uv exits.
install_environment() (
    local dir=$1
    shift
    stage "$dir/.venv"
    if [[ -e $dir/.venv || -L $dir/.venv ]]; then
        [[ -d $dir/.venv && ! -L $dir/.venv ]]
        grep -q '^uv = ' "$dir/.venv/pyvenv.cfg"
        grep -Eq '^version_info = 3\.12(\.|$)' "$dir/.venv/pyvenv.cfg"
    fi
    (cd "$dir" && UV_PROJECT_ENVIRONMENT="$tmp" uv sync --frozen --no-dev --python 3.12 "$@")
    learner_ready "$tmp"
    preserve "$dir/.venv"
    trap - EXIT
    ln -sT "${tmp##*/}" "$dir/.venv"
)

install_learner() {
    local dir=$1 repo=$2 sha=$3
    shift 3
    if [[ ! -e $dir/.git ]] || ! git -C "$dir" rev-parse --verify -q HEAD >/dev/null 2>&1; then
        install_checkout "$dir" "$repo" "$sha"
    fi
    [[ $(git -C "$dir" rev-parse HEAD) == "$sha" ]] || {
        printf 'Expected %s revision %s\n' "$dir" "$sha" >&2
        return 1
    }
    git -C "$dir" diff --exit-code HEAD --
    printf '%s revision %s\n' "$dir" "$sha"
    sha256sum "$dir/uv.lock"
    if ! learner_ready "$dir/.venv"; then
        install_environment "$dir" "$@"
    fi
    python=$dir/.venv/bin/python
}

# Older interrupted overlays can contain a subset of the wheel files or
# a partly patched MJLab. Refuse any unrelated or modified file.
publish_overlay() {
    local dir=$1 prefix=$2 source=${3-} file relative
    if [[ -e $dir || -L $dir ]]; then
        [[ -d $dir && ! -L $dir ]]
        find "$dir" ! -type d -print0 | while IFS= read -r -d '' file; do
            relative=${file#"$dir"/}
            [[ -f $file && ! -L $file ]]
            cmp -s "$file" "$prefix/$relative" && continue
            if [[ -z $source ]] || ! cmp -s "$file" "$source/$relative"; then
                printf 'Refusing to replace changed cache file %s\n' "$file" >&2
                exit 1
            fi
        done
        preserve "$dir"
    fi
    mv -T -- "$prefix" "$dir"
}

check_mjlab() {
    sha256sum -c - <<PATCHED
1e09172d0f215307a1c45e3196163c647404218b7893f557f467d4d4c2c19536  $1/sim/sim.py
55c590a625bdc7d68c14dcd041d5cec0443ca95398e05373545bf2a8af89643c  $1/sim/sim_data.py
PATCHED
}

install_mjlab() (
    local source=pollen-env/.venv/lib/python3.12/site-packages/mjlab
    stage warp41/mjlab
    cp -R "$source" "$tmp/mjlab"
    patch --batch --fuzz=0 -p1 -d "$tmp" < "$bench/mjlab-1.3.0-warp41.patch"
    check_mjlab "$tmp/mjlab" >/dev/null
    publish_overlay warp41/mjlab "$tmp/mjlab" "$source"
)

check_warp() (
    cd "$1" || exit 1
    sha256sum -c --quiet - <<'WARP'
38f226d364639c649496c689d82d34514cef952465bb7fcfbc762dc52f6efe9c  mujoco/__init__.py
2852f4630c71b1d07cb37f342b62dd2bf4cb81b3da76d7d1fdd3834fae04d627  mujoco_warp/__init__.py
212afb7ede1fe68de66961e68f315b94a60fd528afb357b7121b8533ae65c250  warp/__init__.py
WARP
)

install_warp() (
    stage warp41
    uv pip install --python "$python" --target "$tmp/warp41" --no-deps \
        --only-binary :all: --require-hashes -r - <<'WHEELS'
mujoco==4.1.0 --hash=sha256:eda027b90442bbd786862f7a2d6125162712ea2a5066228413678c3ed02b359b
mujoco-core==4.1.0 --hash=sha256:9c35d8549a606c173328d1a50b0c2fa470e27f6ed0e57dadc2e1f1db1ff674dc
mujoco-studio==4.1.0 --hash=sha256:3054e306efd58823027d85ea34afe9e8f0e5f8939291056d09d70e73a02ee55c
mujoco-studio-wasm==4.1.0 --hash=sha256:588562726c1ace9d78e3778a17f944b23b904376fa5ea26fa52840c5267e8f7f
mujoco-warp==4.1.0 --hash=sha256:246c9268f3fb35a2ab470ea7c7ed42a38260bb92a00ac23abdd07b3db5bec2b4
warp-lang==1.20.1 --hash=sha256:6b04a0f2bdba5a6ec3dac2339a5ed3b54ee5339daf14713d9a56ca667c2b0d72
WHEELS
    check_warp "$tmp/warp41"
    publish_overlay warp41 "$tmp/warp41"
)

install_overlay() {
    if [[ ! -f warp41/mujoco/__init__.py || ! -f warp41/mujoco_warp/__init__.py || ! -f warp41/warp/__init__.py ]]; then
        install_warp
    else
        check_warp warp41
    fi
    sha256sum warp41/{mujoco,mujoco_warp,warp}/__init__.py
    if [[ $learner == microduck ]]; then
        if ! check_mjlab warp41/mjlab >/dev/null 2>&1; then
            install_mjlab
        fi
        check_mjlab warp41/mjlab
    fi
}

download_asset() (
    local url=$1 file=$2 digest=${3-}
    stage "$file"
    curl -fsSL --retry 3 "$url" -o "$tmp/asset"
    if [[ -n $digest ]]; then
        echo "$digest  $tmp/asset" | sha256sum --quiet -c -
    fi
    mv -nT -- "$tmp/asset" "$file"
    [[ ! -f $tmp/asset ]]
)

install_assets() (
    local sonic=AgibotTech/sonic_for_a3/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1
    local robot=gear_sonic/data/assets/robot_description
    local files tmp target=$PWD/a3-089-assets
    files=$(grep -E '  (a3_089_rigid_foot_loop\.xml|meshes/collision_089/[^/]+\.STL)$' "$bench/agibot_speed/SHA256SUMS")
    [[ $(wc -l <<< "$files") == 21 ]]
    if [[ ! -d $target ]]; then
        [[ ! -e $target && ! -L $target ]]
        stage a3-089-assets
    fi
    cd "${tmp:-$target}"
    if [[ ! -d meshes/collision_089 ]]; then
        online meshes/collision_089
        mkdir -p meshes/collision_089
    fi
    while read -r digest file; do
        if [[ ! -f $file ]]; then
            local url="https://raw.githubusercontent.com/$sonic/$robot/mjcf/$file"
            if [[ $file == meshes/* ]]; then
                url="https://media.githubusercontent.com/media/$sonic/$robot/urdf/a3/$file"
            fi
            download_asset "$url" "$file" "$digest"
        fi
    done <<< "$files"
    sha256sum -c - <<< "$files"
    if [[ $offline == online ]]; then
        for file in LICENSE NOTICE; do
            [[ -e $file ]] || download_asset "https://raw.githubusercontent.com/$sonic/$file" "$file"
        done
    fi
    if [[ -n ${tmp-} ]]; then
        mv -T -- "$tmp" "$target"
    fi
)

install_toolkit() (
    stage cuda-13.4.92
    local dir=$tmp
    uv pip install --python "$python" --target "$dir" --no-deps \
        --only-binary :all: --require-hashes -r - <<'WHEELS'
nvidia-cuda-crt==13.4.92 --hash=sha256:731ce3de11df8add8306404417a1edaede225dbe27eb233aed37c8de9d4fe720
nvidia-cuda-nvcc==13.4.92 --hash=sha256:a1f3bfb27299e060b444d5df1f4bcd762501326cf0fd3141ed61756816ab9a0e
nvidia-cuda-nvrtc==13.4.92 --hash=sha256:5ce8c97b00b232c4f50c8c4b5a3b68cafee08bdb82ea86f2052ff01d03194f4a
nvidia-cuda-runtime==13.4.92 --hash=sha256:9641f797da20ce1dd8e779b6e96d08cf9ba564cec8e8225458811ee26423f3a5
nvidia-nvjitlink==13.4.92 --hash=sha256:e0391f24ed94ec879b84e3da4d4ec320c879aff681f2c7a638462f7199284323
nvidia-nvvm==13.4.92 --hash=sha256:e4c81cb321dd9743bcf871c5e7e8fecd7f05dea607944426e102bdda8d49e137
WHEELS
    curl -fsSL --retry 3 https://github.com/NVIDIA/cccl/archive/refs/tags/v3.4.3.tar.gz -o "$dir/cccl.tar.gz"
    echo "2b3eee7b044f528408b45ab85535ce6c7430b063d5bc939599a4e038da7cf6fb  $dir/cccl.tar.gz" | sha256sum -c -
    tar -xzf "$dir/cccl.tar.gz" -C "$dir"
    local cuda=$dir/nvidia/cu13
    ln -s libcudart.so.13 "$cuda/lib/libcudart.so"
    mkdir -p "$cuda/include/cccl"
    ln -s ../../../../cccl-3.4.3/{cub/cub,thrust/thrust,libcudacxx/include/{cuda,nv}} "$cuda/include/cccl/"
    test -r "$cuda/include/cccl/cub/cub.cuh"
    test -x "$cuda/bin/nvcc"
    mv -T -- "$dir" cuda-13.4.92
)

case $learner in
    mjlab)
        install_learner mjlab mujocolab/mjlab ee7df0329cac999e9dec69415ee2346151fc9be9 --no-install-project --extra cu130
        install_assets
        ;;
    microduck)
        install_learner pollen-env pollen-robotics/microduck_rl 5cb94acc14fdaeca0e0e2b20e076b18761db0aaf
        ;;
    *) exit 2 ;;
esac
install_overlay
if [[ $toolkit == install && ! -d cuda-13.4.92 ]]; then
    install_toolkit
fi
