# Training in Rumoca Lab

In **Entities**, choose a robot and click **Train** beside **Start simulation**.
Choose the task in the Lab workspace. **Watch training** opens a live run
and **Watch replay** opens a recording. Older links to `/training/?task=…`
redirect here. The [Modelica declarations](../../../modelica/packs/RumPakStd/TrainingTasks.mo)
describe what each robot can learn. The local installation supplies the
trainer, CUDA products, resources and permitted sizes.

## Open the library

From the repository root with Rust, Cargo and Node installed, run

```sh
npm ci --prefix packages/lab --ignore-scripts
cargo xtask web train
```

Open [Rumoca Lab](http://127.0.0.1:48652/) on the same machine. This command
builds just the training cards and generated views. Without local trainers
you can still browse the Modelica tasks. **Train** is disabled until you
install a trainer. Use `--site PATH` for an existing full Lab build containing
`library/index.html`. Use `--port` to change the loopback port.

To enable a native task, point `--study` at your local
[robot study](../../../examples/benchmarks/robot-training/) output, including
`modules` and `raw`. Use products compiled for this GPU and this checkout.
A partial study is sufficient. For example, after preparing the study's
reference dependencies in the CUDA development environment, run

```sh
cargo xtask verify robot-study --robot microduck --method nabla-po \
  --scale batch --smoke --output target/duck-study
cargo xtask web train --study target/duck-study
```

The widest saved MicroDuck initial state determines the available batch sizes.
Use `--duck-initial PATH/initial.json` for a larger, compatible set.
For G1 and AgiBot carry, supply the shared library file `--cublas`. AgiBot
also needs its P1 MJCF with a sibling `meshes` directory if the headless
study lacks a rendering rig. The launcher checks the reconstructed plant
against the study before using the meshes. To include the official
[MicroDuck PPO comparison](../../../examples/benchmarks/microduck_training/#run-the-mujoco-warp-reference),
add `--pollen` with its pinned upstream checkout and prepared `.venv`.
It also works alone.

```sh
cargo xtask web train --study "$STUDY" --cublas "$CUBLAS" \
  --agibot-mjcf "$A3_MJCF" --pollen "$POLLEN_RL" --output target/lab-training
```

1. Choose an entity. To pick a specific task before opening the workspace,
   select a training world in **World** and choose **Training task**.
2. Click **Train**. Select a budget in learner updates. **Live view** records
   the poses. **Benchmark** omits recording. Select a fixed world count for
   an immediate run or **Auto** and **Auto size worlds** to measure first.
3. Inspect the estimate, fresh measurements and any calibration warning.
   **Go** starts the selected training run. Probes do not train the starting
   policy. For repeatable comparisons keep the number of worlds, algorithm,
   task, seed and recording mode fixed.
4. Use **All**, **Group** or **One world** to change what you see. Pausing
   playback leaves the learner running. **Stop** stops the training process.
   Keep the output directory for recordings, checkpoints and timing profiles.

Pollen PPO uses 15 motors and tracks velocity and head pose. Rumoca's
experimental MicroDuck ∇PO task uses 14 motors and a straight-line target.
They share an entity and GUI. Their rewards and speeds cannot establish
an algorithm or simulator speedup. Use `cargo xtask verify robot-study` for
matched runs. The two humanoids currently have a level-ground 2 kg box
task. Success at this task does not establish safe stair climbing or handling
arbitrary payloads.

## Add a task

Add `TrainingTasks.mo` at a registered source pack's root, list `TrainingTasks`
in `package.order` and restart the launcher. Use the same fully qualified
entity as the model browser, including the entry class. For example, for a
pack called `Local` with a `Cart.Plant` entity, write

```modelica
within Local;
model TrainingTasks
  constant Rumoca.ReinforcementLearning.TrainingTask balance(
    id="cart-balance", entity="Local.Entities.Cart.Plant", name="Cart",
    world="Workshop", title="Balance", method="PPO", engine="Local",
    description="Stay upright while tracking a velocity command.",
    steps=16, dt=0.02);
end TrainingTasks;
```

The compiler flattens each pack's declarations and rejects duplicate task IDs.
Use literal metadata. `steps` counts policy decisions per world and update.
`dt` is the decision interval in seconds. Optional `rewardScale` sets the
denominator of the displayed normalized score. Omit it to use raw rewards.
The record describes the training job. Implement the policy, reward and
dynamics separately.

## Install a trainer

`--tasks PATH.json` accepts a trusted local array. It may accompany `--study`
if task IDs are distinct. Executable paths never come from a Modelica pack
or a browser request. The default `native` adapter can serve any compatible
trainer. For example, a single rigid cart with no articulated joints could
use this installation file with your own executable and GLB.

```json
[
  {
    "id": "cart-balance",
    "kind": "native",
    "program": "/opt/cart/train",
    "args": ["--out", "{output}", "--worlds", "{worlds}", "--updates", "{updates}", "--seed", "{seed}"],
    "recordArgs": ["--poses"],
    "mesh": "/opt/cart/cart.glb",
    "rig": {"links": ["base"], "parents": [-1], "height": 1, "spacing": 2},
    "q0": [0, 0, 0.5, 1, 0, 0, 0],
    "worlds": 128,
    "counts": [64, 128, 192, 256],
    "probes": [64, 128, 256],
    "lengths": [100, 600],
    "seed": 42,
    "profileId": "cart-v1",
    "profileFiles": ["/opt/cart/plant.cubin"]
  }
]
```

The host substitutes whole arguments only and appends `recordArgs` for
live runs. `counts` must be increasing and include `worlds`. Use `probes`
to measure a subset. Set `profileId` and list timing-sensitive files for
profile reuse. Change the ID when external settings change. The host also
hashes the executable. A native task without an ID for its timing profile
recalibrates at each sizing.

Write `result.json` in the given output directory on success. Include
`worlds`, `horizon` (the declared `steps`), `updates`, `seed`, `elapsed_s`,
`first_update_s` and `warm_update_ns`. The last field is an array of positive
integer durations after the first update. Measure whole training updates,
including rollout, learning and any recording. Flush lines beginning
`update N reward ` to the log for progress in benchmark mode.

For live runs append `poses.bin` using little-endian numbers. See
[the Rust producer](../../../crates/rumoca-exec-cuda/examples/microduck_first_order/preview.rs)
and [the reader](recording.mjs).

* Start with ASCII `RUMLAB01` and four unsigned 32-bit integers for worlds,
  steps, updates and pose width (`q0.length`).
* For every update, loop over steps, then worlds. Write a pose as 32-bit
  floats followed by its reset age as a signed 32-bit integer.
  The pose stores position in metres, quaternion in WXYZ
  order and one angle in radians per child link. Use the rig's parent-first
  link order and the GLB's named bind transforms.
* Finish each update with three 32-bit floats for cumulative elapsed seconds,
  mean reward per decision and cumulative reset count. Flush only complete
  updates. The viewer reads one update at a time and skips interpolation
  at resets.

For a rig with hinges, add local `axes` vectors aligned with `links`.
The base uses parent −1. The default hinge axis is Y. The viewer uses
Z up in simulation coordinates.
