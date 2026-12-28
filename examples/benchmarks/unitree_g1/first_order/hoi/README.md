# G1 pick-up and carry

This comparison uses the [NablaPO box demo](https://github.com/sailab-ai/NablaPO/blob/7519cca7154688844a46f1864e962f509298730f/configs/demos/hoi_box.toml).
An articulated Unitree G1 approaches a free 2 kg box, lifts it and carries
it on level ground. The task follows one OmniRetarget reference motion.
The controller acts at 50 Hz with four 5 ms substeps, five Newton iterations,
2,048 learner windows of 64 control steps and the original 1,000-row replay.
The training sampler draws from 545 start frames, including validated poses
already in contact. Every evaluation starts at the beginning of the clip.

## Reference run

Use the [first-order environment](../README.md) and the pinned NablaPO
checkout with NablaEngine 1.0.5. Keep the data, outputs and caches outside
the source tree. In the CUDA development shell, run

```sh
export OMNIRETARGET_DIR="$HOME/.cache/rumoca/omniretarget"
bash "$NABLAPO/scripts/download_omniretarget.sh" "$OMNIRETARGET_DIR"
export CUDA_VISIBLE_DEVICES=0 MUJOCO_GL=disable
export XLA_PYTHON_CLIENT_PREALLOCATE=false XLA_PYTHON_CLIENT_MEM_FRACTION=0.85
out=$(mktemp -d)
cargo xtask verify nabla "$NABLAPO" "$out/reference" --python "$NABLAPO_PY" \
  hoi --clips "$OMNIRETARGET_DIR" --collectors 2048 --updates 600 --seed 0
```

The command checks the clip digest before training. Add `--report-only`
before `hoi` to validate and summarize the output. The upstream defaults
use 4,096 collectors and 3,000 updates. The example reduces the replay
collector width and the duration to fit the local 3090 experiment. Compare
runs with identical arguments. The number of unique states available for
replay depends on collector width.

## Scoring

The original evaluator tests the averaged actor every 100 updates in 256
worlds for 656 transitions. Success requires remaining upright with box
position error below 20 cm and orientation error below 30 degrees throughout.
Report the first evaluation with at least 90% success, subsequent drops,
and the final success rate. The trainer's clock excludes setup and the
evaluation calls. Cumulative learner transitions per second include policy
and value updates, with collector work in elapsed time only. Report startup
and evaluation overhead separately.

[BoxCarry.mo](BoxCarry.mo) defines the 11 reward terms and the position and
orientation errors. Each component of the derivative vector is an
instantaneous per-transition value. Read the right-hand side once per
control step without a second timestep scaling. The reference command
uses upstream physics and learning throughout. Computing these task
terms alone does not measure native simulator performance.

## Attribution

The Modelica task adapts the [NablaPO task equations](https://github.com/sailab-ai/NablaPO/tree/7519cca7154688844a46f1864e962f509298730f/src/nablapo/tasks/hoi)
by The NablaPO Authors under Apache-2.0. See [NOTICE](NOTICE) and the
[repository license](../../../../../LICENSE). See also
[Lu et al., ∇PO](https://arxiv.org/abs/2611.39503) and
[Lu et al., NablaEngine](https://arxiv.org/abs/2612.14423).
