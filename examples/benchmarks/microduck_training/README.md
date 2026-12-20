# Pollen MicroDuck flat training benchmark

The reference uses Pollen Robotics' pinned `Mjlab-Velocity-Flat-MicroDuck`
task and the packages in its lockfile. It trains velocity and head-pose
tracking using the upstream scene, commands, curriculum and PPO settings.
The five-update smoke run exercises the training pipeline. Use the
same environment count, seed and checkpoint schedule for a timed pair.

## Reference run

Use the Nix CUDA shell and pass the interpreter from a dedicated Python
environment for reference tooling. The runner checks out the pinned source
and uses `uv sync --frozen` to provision its own environment.

```sh
nix develop .#ci-template-cuda --command /path/to/reference/bin/python \
  examples/benchmarks/microduck_training/run.py target/microduck-flat-smoke \
  --uv /path/to/uv --task Mjlab-Velocity-Flat-MicroDuck \
  --profile smoke --environments 8 --iterations 5
```

Pass `--profile full` for an ordinary run using 4,096 worlds and the
upstream PPO update budget. The runner records wall time from the first
PPO update through the final checkpoint, and reports setup, rollout and
optimizer times. It also saves the resolved environment and agent
configuration, TensorBoard events and checkpoints. Enable `--record-worlds`
in a separate run for rollout captures.

## Shared evaluation

```sh
nix develop .#ci-template-cuda --command \
  target/microduck-training/upstream/.venv/bin/python \
  examples/benchmarks/microduck_training/evaluate.py \
  target/microduck-flat-smoke/Mjlab-Velocity-Flat-MicroDuck --all-checkpoints
```

The evaluator runs both policies in the pinned reference environment with
the same held-out seeds. It accepts upstream checkpoints and compatible
ONNX policies. A frame scores when the duck has survived and tracks
linear velocity, yaw rate and all four head-pose commands within the
protocol tolerances. A successful training comparison requires both
policies to reach the same threshold.

The Rumoca physics candidate and its paired performance results are
pending.
