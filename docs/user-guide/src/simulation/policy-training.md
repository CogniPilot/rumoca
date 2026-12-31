# Train a Policy in Modelica

Run `NativeWalker.Train` with `rumoca sim` from the repository root.
The [MicroDuck benchmark instructions](https://github.com/CogniPilot/rumoca/tree/main/examples/benchmarks/microduck_training#run-the-native-flat-walker)
include the complete command.

The model starts two environments, collects 32 control transitions, and
returns the final policy weights and per-update rewards and losses. The
training loop advances each environment explicitly, so `--t-end 0`
is enough to run the whole job. The benchmark launcher also writes an ONNX
actor, its observation and action metadata, and an importable Modelica policy.
This short run checks that training works.

## Start training from an entity

From the repository root, install the viewer dependencies and open the
local training library.

```bash
npm ci --prefix packages/lab --ignore-scripts
cargo xtask web train
```

Open [Rumoca Lab](http://127.0.0.1:48652/) and choose an entity. Lab finds
the training worlds and tasks published by its Modelica pack. If you use
the full model library, click **Train** beside the simulation or preview
button. This opens the training workspace for that robot without launching
a run. Use **Watch training** to return to a running task.

To run a task, start Lab with its local trainer. For example, use
`cargo xtask web train --study target/duck-study` after preparing a
MicroDuck ∇PO study. The [Lab setup instructions](https://github.com/CogniPilot/rumoca/tree/main/packages/lab/training)
also cover Pollen PPO, G1 and AgiBot carry, and installing your own trainer.
Tasks without an installed trainer stay visible for inspection.

To choose a task before opening the workspace, select a training **World**
and **Training task**, then click **Train**. Choose
a fixed number of worlds or let [Auto size worlds](../codegen/compute-identification.md#choose-a-training-schedule-and-world-count)
measure the deployment. Review the recommendation and press **Go**.
**Live view** records poses for replay. **Benchmark** skips pose recording.
Use the reward curve to monitor training. Evaluate task success separately.

### Publish a task in a Modelica pack

Create `TrainingTasks.mo` at the root of a registered source pack under
`modelica/packs` and add `TrainingTasks` to its `package.order`. Use a
constant `Rumoca.ReinforcementLearning.TrainingTask` per task. Here is an
example for an existing cart entity in a pack called `Local`.

```modelica,fragment,context-training-task
within Local;
model TrainingTasks
  constant Rumoca.ReinforcementLearning.TrainingTask balance(
    id="cart-balance", entity="Local.Entities.Cart.Plant", name="Cart",
    world="Workshop", title="Balance", method="PPO", engine="Local",
    description="Stay upright while tracking a velocity command.",
    steps=16, dt=0.02);
end TrainingTasks;
```

Use a globally unique ID and the full class path the model browser displays.
Here, each update collects 16 decisions per world, 20 ms apart. Use literal
values for the task metadata. Set `rewardScale` to a positive reference
reward if you want a normalized display. This changes only the chart.
Restart the launcher to regenerate the catalog. Lab groups tasks by entity
and world. It reads executable paths and local assets from the installation.

## Configure a walking task

For MicroDuck, extend the supplied training model and set the command and
training parameters. Both robots accept forward speed and leftward speed in
metres per second, followed by yaw rate in radians per second.
`NativeWalker` lives in `examples/benchmarks/microduck_training/NativeWalker.mo`,
so compile this model from the repository root with that file loaded.

```modelica,fragment,context-native-walker
model TrainMicroDuck
  extends NativeWalker.Train(command={0.25,0,0}, worlds=2, updates=2);
end TrainMicroDuck;
```

For AgiBot, bind the imported rig to the supplied walking plant. The rig
provides the links, inertias, coupled joints and contact shapes. The repository
does not ship it: first generate `AgibotA3UltraP1.mo` from AgiBot's model
description and `Sonic089CollisionGeometry.mo` from its collision meshes, as the
[AgiBot asset instructions](https://github.com/CogniPilot/rumoca/tree/main/modelica/packs/RumPakStd/Entities/AgibotA3Ultra)
describe.

```modelica,fragment,context-agibot-walk
model WalkAgiBot
  extends RumPakStd.Entities.AgibotA3Ultra.VelocityTrainingPlant(
    rig=AgibotA3UltraP1.Data(selfColliders=Sonic089CollisionGeometry()),
    command={0.4,0,0});
end WalkAgiBot;
```

The simulator's AgiBot training profile runs this plant with the shared
`HostedPPO` update model. Use `NativeWalker.Train` for the complete MicroDuck
PPO run in Modelica.

Edit `Microduck.FlatWalking.reward` or `AgibotA3Ultra.VelocityTask` to
change what the robot learns. The articulated-body, contact and integration
equations come from the library. To change which algorithms a plant uses,
redeclare its solver functions. `AgibotA3Ultra.Plant` exposes `solveInertia`
for the packed mass solve and `queryScene` for the terrain contact query.

## Define an environment

For another task, extend `Rumoca.ReinforcementLearning.PPO.Trainer` and set
`stateCount`, `observationCount`, and `actionCount`. Redeclare two functions.

- `reset` takes a seed and returns the initial state and observation.
- `step` takes the current state and a policy action. It returns the next
  state and observation, a reward, and flags for episode end and step success.

The environment owns the physics, observation features, rewards and action
limits. PPO handles sampling, episode resets, advantage estimation and
weight updates. Set `worlds`, `rolloutSteps`, `updates`, `epochs`, and
`seed` in the training model. For an environment with configurable geometry
or commands, bind those values to the reset and step functions in the call
to `PPO.train`, as `NativeWalker.Train` does. To use the learned policy, call
`PPO.policy` with the saved weights and take its mean action.

See the [ReinforcementLearning library reference](../../library/reference.html?class=Rumoca.ReinforcementLearning)
for the Modelica interfaces and worked examples.
