# Prepare the external MuJoCo Warp 4.1 training references

Use a fresh directory and two separate learners. Both import the same
[MuJoCo](https://pypi.org/project/mujoco/4.1.0/),
[MuJoCo Warp](https://pypi.org/project/mujoco-warp/4.1.0/) and
[Warp](https://pypi.org/project/warp-lang/1.20.1/) wheels from `$WARP41`.
The lockfiles supply the rest of each training environment.

| Reference | MJLab | RSL-RL | PyTorch on Linux x86-64 | Physics in the upstream lockfile |
|---|---|---|---|---|
| [MicroDuck alpha_walking](https://github.com/pollen-robotics/microduck_rl/tree/2f1f76bc6abb4df32ebf46510215b3d2c497c2b9) | 1.3.0 with [adapter patch](mjlab-1.3.0-warp41.patch) | 5.0.1 | 2.9.1+cu128 | MuJoCo 3.10.0, MuJoCo Warp 3.8.1 |
| [AgiBot SONIC 089](https://github.com/mujocolab/mjlab/tree/ee7df0329cac999e9dec69415ee2346151fc9be9) | 1.6.0 | 5.5.2 | 2.14.0+cu130 | MuJoCo Core and MuJoCo Warp 4.2.0 |

Run these blocks in one Bash shell from the Rumoca root. Use Linux x86-64,
CPython 3.12, [uv](https://docs.astral.sh/uv/), Git, curl, GNU patch and
sha256sum. Allow space for two CUDA-enabled PyTorch installations. On NixOS
use the repository's `nix develop .#ci-template-cuda` shell with Python 3.12
and uv on PATH. Keep these dependencies outside the Rumoca checkout.

## Pin the learners

Fetch Pollen's task by SHA because the release manifest lists it outside
the published branches. The optional LFS motion clip is unused by velocity2.
The reference machine used [a separate Pollen checkout](https://github.com/pollen-robotics/microduck_rl/tree/5cb94acc14fdaeca0e0e2b20e076b18761db0aaf)
for its dependency lock and task entry point. Keep both revisions so the
interpreter sees the same packages while the task itself comes from the release.

```bash
set -euo pipefail
ROOT=$(pwd -P)
REFS=$(mktemp -d "$HOME/rumoca-rl.XXXXXXXX")
echo "Reference directory $REFS"
POLLEN="$REFS/pollen"
POLLEN_ENV="$REFS/pollen-env"
MJLAB="$REFS/mjlab"
BUNDLE="$REFS/441tzs6d_3750"
ASSETS="$REFS/a3-089-assets"
WARP41="$REFS/warp41"
PY312=$(command -v python3.12)

fetch_revision() {
  git init -q "$1"
  git -C "$1" fetch --depth=1 "$2" "$3"
  GIT_LFS_SKIP_SMUDGE=1 git -C "$1" checkout --detach FETCH_HEAD
  test "$(git -C "$1" rev-parse HEAD)" = "$3"
}
fetch_revision "$POLLEN" https://github.com/pollen-robotics/microduck_rl.git \
  2f1f76bc6abb4df32ebf46510215b3d2c497c2b9
fetch_revision "$POLLEN_ENV" https://github.com/pollen-robotics/microduck_rl.git \
  5cb94acc14fdaeca0e0e2b20e076b18761db0aaf
fetch_revision "$MJLAB" https://github.com/mujocolab/mjlab.git \
  ee7df0329cac999e9dec69415ee2346151fc9be9

(cd "$POLLEN_ENV" && uv sync --frozen --no-dev --python "$PY312")
(cd "$MJLAB" && uv sync --frozen --no-dev --no-install-project --python "$PY312" --extra cu130)
POLLEN_PYTHON="$POLLEN_ENV/.venv/bin/python"
MJLAB_PYTHON="$MJLAB/.venv/bin/python"
POLLEN_SITE="$POLLEN_ENV/.venv/lib/python3.12/site-packages"
POLLEN_BLAS="$POLLEN_SITE/nvidia/cublas/lib"
BLAS="$MJLAB/.venv/lib/python3.12/site-packages/nvidia/cu13/lib"
test -r "$POLLEN_BLAS/libcublasLt.so.12"
test -r "$BLAS/libcublasLt.so.13"
```

The release lock pins [BAM at 62bd8ce](https://github.com/Rhoban/bam/tree/62bd8ce12154340be97e06f7f41a0ca8f116d967).
The benchmark environment pins 7aa9bb8. The MJLab actuator adapter
and the selected XL330 m6 motor parameters match byte for byte. The
[changes](https://github.com/Rhoban/bam/compare/62bd8ce12154340be97e06f7f41a0ca8f116d967...7aa9bb8c2d6d926fb60972e3de121893a3d7d6ec)
affect another motor and a friction routine outside this task's adapter.

## Install the shared physics packages

Install into an empty overlay to keep each learner's dependencies intact.
The `mujoco` distribution supplies the package metadata the reference checks.
The `mujoco-core` wheel supplies the native bindings. Both must be 4.1.0.

```bash
mkdir "$WARP41"
uv pip install --python "$POLLEN_PYTHON" --target "$WARP41" --no-deps \
  --only-binary :all: --require-hashes -r - <<'WHEELS'
mujoco==4.1.0 --hash=sha256:eda027b90442bbd786862f7a2d6125162712ea2a5066228413678c3ed02b359b
mujoco-core==4.1.0 --hash=sha256:9c35d8549a606c173328d1a50b0c2fa470e27f6ed0e57dadc2e1f1db1ff674dc
mujoco-studio==4.1.0 --hash=sha256:3054e306efd58823027d85ea34afe9e8f0e5f8939291056d09d70e73a02ee55c
mujoco-studio-wasm==4.1.0 --hash=sha256:588562726c1ace9d78e3778a17f944b23b904376fa5ea26fa52840c5267e8f7f
mujoco-warp==4.1.0 --hash=sha256:246c9268f3fb35a2ab470ea7c7ed42a38260bb92a00ac23abdd07b3db5bec2b4
warp-lang==1.20.1 --hash=sha256:6b04a0f2bdba5a6ec3dac2339a5ed3b54ee5339daf14713d9a56ca667c2b0d72
WHEELS

cp -R "$POLLEN_SITE/mjlab" "$WARP41/mjlab"
patch --batch --fuzz=0 -p1 -d "$WARP41" \
  < "$ROOT/examples/benchmarks/mjlab-1.3.0-warp41.patch"
(cd "$WARP41" && sha256sum -c - <<'PATCHED'
1e09172d0f215307a1c45e3196163c647404218b7893f557f467d4d4c2c19536  mjlab/sim/sim.py
55c590a625bdc7d68c14dcd041d5cec0443ca95398e05373545bf2a8af89643c  mjlab/sim/sim_data.py
PATCHED
)
```

The patch adapts [MJLab 1.3.0](https://pypi.org/project/mjlab/1.3.0/) to
the new driver query, removes the retired `ls_parallel` assignment, checks
the batched-array flag and reconstructs missing site and geometry rotation
matrices from quaternions. Apply it only to the overlay copy. AgiBot puts
`$MJLAB/src` first and therefore uses its own simulation adapter.

## Download the verified inputs

The [Pollen bundle](https://huggingface.co/pollen-robotics/microduck-training/tree/f6514b130383bca68e1ff456e398e0915849364f/bundles/velocity2/441tzs6d_3750)
contains the training checkpoint, including both networks and Adam state.
Keep it outside the clean source checkout.

```bash
mkdir "$BUNDLE"
release=https://huggingface.co/pollen-robotics/microduck-training/resolve
release="$release/f6514b130383bca68e1ff456e398e0915849364f/bundles/velocity2/441tzs6d_3750"
for file in bundle.json wandb_config.yaml model_3750.pt
do
  curl -fsSL --retry 3 "$release/$file" -o "$BUNDLE/$file"
done
(cd "$BUNDLE" && sha256sum -c - <<'POLLEN_FILES'
603199affa8937ff765e63e64c4dbba3fd94df1b0917bac1193ffdb02cffdb36  bundle.json
439bfc0d149574a8c72a3cf49e7459ee9459622f2e5f674854cfcc43db5c459a  wandb_config.yaml
702c01bd02aeda1d7869390342e00298193e7071d475f3776e0a6eedfc5c8209  model_3750.pt
POLLEN_FILES
)
```

AgiBot loads the [SONIC 089 model](https://github.com/AgibotTech/sonic_for_a3/tree/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1/gear_sonic/data/assets/robot_description)
and its 20 collision meshes. Fetch Git LFS objects via the media endpoint
and verify the bytes against [SHA256SUMS](agibot_speed/SHA256SUMS).

```bash
sonic=AgibotTech/sonic_for_a3/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1
robot=gear_sonic/data/assets/robot_description
mkdir -p "$ASSETS/meshes/collision_089"
for file in LICENSE NOTICE "$robot/mjcf/a3_089_rigid_foot_loop.xml"
do
  curl -fsSL --retry 3 "https://raw.githubusercontent.com/$sonic/$file" \
    -o "$ASSETS/${file##*/}"
done
grep -E '  (a3_089_rigid_foot_loop\.xml|meshes/collision_089/[^/]+\.STL)$' \
  "$ROOT/examples/benchmarks/agibot_speed/SHA256SUMS" > "$ASSETS/reference.sha256"
test "$(wc -l < "$ASSETS/reference.sha256")" -eq 21
while read -r digest file
do
  if [[ "$file" == meshes/* ]]; then
    curl -fsSL --retry 3 "https://media.githubusercontent.com/media/$sonic/$robot/urdf/a3/$file" \
      -o "$ASSETS/$file"
  fi
done < "$ASSETS/reference.sha256"
(cd "$ASSETS" && sha256sum -c reference.sha256)
```

These are the external `mjlab-agibot` inputs. The separate
[`agibot-speed` gate](agibot_speed/README.md#run-locally) also checks
two pre-generated Modelica files in the full CI fixture.

## Check module resolution before timing

Use the same import order as the two xtasks. These checks verify the CPU
bindings and learner packages without starting training.

```bash
check_imports() {
  MUJOCO_GL=disable PYTHONPATH="$2/src:$WARP41" "$1" - "$2" "$3" "$4" "$5" "$6" "$WARP41" <<'PY'
import sys
import tomllib
from importlib.metadata import version
from pathlib import Path
import mjlab, mujoco, mujoco_warp, torch, warp
checkout, source, lab, rsl, pytorch, overlay = sys.argv[1:]
assert Path(mjlab.__file__).resolve().parent == Path(source).resolve()
if lab == "1.3.0":
    import mjlab_microduck
    assert Path(mjlab_microduck.__file__).resolve().is_relative_to(Path(checkout) / "src")
    assert version("mjlab") == lab
else:
    assert tomllib.loads((Path(checkout) / "pyproject.toml").read_text())["project"]["version"] == lab
assert (version("rsl-rl-lib"), torch.__version__) == (rsl, pytorch)
assert (mujoco.mj_versionString(), mujoco_warp.__version__, warp.__version__) == ("4.1.0", "4.1.0", "1.20.1")
for module in (mujoco, mujoco_warp, warp):
    assert Path(module.__file__).resolve().parent == (Path(overlay) / module.__name__).resolve()
print(mjlab.__file__, rsl, pytorch, mujoco.mj_versionString())
PY
}
check_imports "$POLLEN_PYTHON" "$POLLEN" "$WARP41/mjlab" 1.3.0 5.0.1 2.9.1+cu128
check_imports "$MJLAB_PYTHON" "$MJLAB" "$MJLAB/src/mjlab" 1.6.0 5.5.2 2.14.0+cu130
test -z "$(git -C "$POLLEN" status --porcelain --untracked-files=all)"
test -z "$(git -C "$MJLAB" status --porcelain --untracked-files=no)"
```

Use `--python "$POLLEN_PYTHON" --libraries "$WARP41"` with `microduck-pollen`.
Use `--python "$MJLAB_PYTHON" --warp41-libraries "$WARP41"` with
`mjlab-agibot`. Omitting the latter overlay selects MJLab's locked 4.2 physics.
