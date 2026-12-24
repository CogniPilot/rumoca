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
