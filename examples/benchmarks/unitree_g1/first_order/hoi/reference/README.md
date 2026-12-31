# External ∇PO carry references

The [G1 recipe](../README.md) runs the pinned [NablaPO trainer](https://github.com/sailab-ai/NablaPO/tree/7519cca7154688844a46f1864e962f509298730f) with its released NablaEngine 1.0.5 package. The A3 result is a **port of that recipe** to a reduced AgiBot A3 Ultra P1. Report each robot separately.

The study checks the Python 3.12 lock, the engine source digest, the patched MuJoCo Warp tree, the Unitree G1 Menagerie manifest and CUDA 12.9.86 for the external build. This reference uses NablaEngine's forest adjoint. The presence of a patched Warp package in the environment does not establish a stock Warp training baseline.

## Generate an A3 comparison

Use a CUDA development environment with cuBLAS and the [first-order prerequisites](../../README.md). Run from the repository root. Set `NABLAPO`, `NABLAPO_PY`, `MENAGERIE_DIR` and `OMNIRETARGET_DIR` to the checkout, interpreter, models and clip directory if using an existing installation. The study command can also populate its own cache on first use by omitting those four options.

```sh
export CUDA_VISIBLE_DEVICES=0 MUJOCO_GL=disable
base=$(mktemp -d)
cargo xtask verify robot-study --method nabla-po --robot agibot \
  --smoke --output "$base/run" \
  --nabla-po "$NABLAPO" --nabla-python "$NABLAPO_PY" \
  --nabla-menagerie "$MENAGERIE_DIR" --nabla-clips "$OMNIRETARGET_DIR" \
  --nabla-nvcc "$NVCC"
```

Set `NVCC` to the CUDA 12.9.86 compiler and keep the native CUDA compiler on `PATH`. Read the printed coverage before interpreting the output. A smoke run checks installation and end-to-end execution. For a full trial, omit `--smoke`, choose `--scale one` or `--scale batch`, and use a fresh output path. Keep the same learner and collector widths in both engines. Training throughput counts learner worlds × 64 decisions × updates divided by elapsed training seconds, including collector work and checkpoint exports. Compilation and independent full-clip evaluation are outside this clock.

### What changes on AgiBot

The port retains the upstream task's anatomical role names, contact pair schema, motion features, free 2 kg box, reward, solver settings, learner and evaluator. It replaces the moving plant, nominal pose and motion. The A3 uses 29 driven joints, welded neck and finger joints, combined body inertias, 33 collision primitives including seven per sole, SONIC gains and MJCF damping and torque limits. It cannot assess dexterous grasping with individual fingers.

The external simulator builds its own scene, resamples the retargeted 30 Hz clip at 50 Hz and independently settles the reset candidates. The adapter checks the resulting arrays against the native inputs. It requires matching FP32 motion, labels and reset mask, with absolute tolerance `1e-6` on independently calculated goal features. The A3 mask includes 320 clear starts and 307 of 335 contact candidates. The G1 has 545 valid starts. Both use the same 256-world nominal evaluation from the beginning of the clip.

The contact score uses the union of the required hand and wrist channels and every channel with at least one positive label anywhere in the full 657-frame library. It counts six of the eleven object contacts on the retargeted A3 clip and nine on G1. All eleven distances and labels still enter the observations. The live contact flags carry no gradient in the pinned recipe.

## Check A3 forward and reverse dynamics

With the paths set as above, reuse the A3 task files from the run. These probes do not invoke a policy.

```sh
ref=examples/benchmarks/unitree_g1/first_order/hoi/reference
"$NABLAPO_PY" -B "$ref/test_controls.py"
a3="$base/run/modules/agibot"
cargo xtask verify nabla "$NABLAPO" "$base/probes" --python "$NABLAPO_PY" \
  hoi --clips "$OMNIRETARGET_DIR" --agibot-task "$a3/task" --capture-controls \
  --assess-native "$a3/physics/carry.cubin"
```

Each probe has four lanes per nonterminal motion frame, totaling 2,624 states. `perturbed` varies velocity and commands at four amplitudes. `bounds` rotates through all 29 hinges. It tests the lower and upper commands and one FP32 value outside each limit. At an unchanged endpoint the engine passes the command derivative. Beyond the endpoint it sets the derivative to zero. Force saturation has a separate rule.

Each directory contains the default engine's capture and an `ordered/` subdirectory for `DK_DEFER_BOX=1`. The script checks matching inputs, commands, contact pairs and adjoint seeds. `--compare-orders` reports the effect of ordering and checks the native state and pullback against the ordered path over one and four 5 ms ticks. The training baseline uses the default path. Keep probe results separate from policy rollouts and throughput. The capture manifest names the command digest explicitly, and `probe.json` records the plant, motion, generator and derivative checks.

The study performs this check once before running either backend on A3 and reuses the verified result across seeds and widths. A standalone native-only run skips the external checks. The assessment covers physics and pullbacks in both corpora. On the perturbed corpus it also compares contact loads, all 11 reward terms, termination and penalty, 918 policy and critic features and their pullbacks. It retains the raw action before saturation. The previous action is the applied command for the preceding probe in that lane. These samples check isolated transitions, without the recurrent controller or optimizer. Omit `--assess-native` to capture only the two external physics corpora.

A CPU regression runs automatically after capture. It verifies the raw file hashes and layouts, regenerates every FP32 input and cotangent, and checks that eight sampled states exercise an interior sphere–capsule projection. To rerun it without a GPU, use the same locked environment and source inputs.

```sh
CUDA_VISIBLE_DEVICES="" JAX_PLATFORMS=cpu PYTHONPATH="$NABLAPO/src" \
  "$NABLAPO_PY" -B "$ref/check_controls.py" "$base/probes" --task "$a3/task"
```

## Inspect command clipping on saved policies

Use the same pinned environment and source inputs as above. Set `study` to
a completed study directory retaining both `raw/` and `modules/`. Select the
matching width for the robot and use an update exported by both trainers.

```sh
ref=examples/benchmarks/unitree_g1/first_order/hoi/reference
PYTHONPATH="$NABLAPO/src" MUJOCO_GL=disable "$NABLAPO_PY" -B \
  "$ref/check_setpoints.py" "$study" agibot --worlds 2560 --update 600 --seed 0
```

Use `g1 --worlds 2048` for the corresponding G1 trial. The CPU diagnostic
reconstructs the pinned evaluation scene and verifies the reference states.
It evaluates each moving-average actor once in FP32 at every valid starting
frame with noise off. It compares the requested next joint targets with
the commands after clipping. Every frame starts with fresh history.

| Archived seed 0 at update 600 | Valid frames | Rumoca with clipping | NablaPO with clipping |
|---|---:|---:|---:|
| G1 | 545 | 0 | 0 |
| AgiBot A3 Ultra | 627 | 290 | 264 |

The A3 [plant](../agibot/HingeRig.mo) and [external adapter](agibot_scene.py)
both restrict position targets to the physical joint range. G1 has wider
position targets. The A3 retargeter
also aims the palms at the sides of the box. A clipped setpoint alone
does not establish torque saturation or explain a failed rollout. Test the
controller and the grasp separately with new training seeds. Retain joint
and effort limits in all simulation variants.
