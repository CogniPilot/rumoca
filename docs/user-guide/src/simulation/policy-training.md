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

For another task, extend `Rumoca.ReinforcementLearning.PPO.Trainer` and set
`stateCount`, `observationCount`, and `actionCount`. Redeclare two functions.

- `reset` takes a seed and returns the initial state and observation.
- `step` takes the current state and a policy action. It returns the next
  state and observation, a reward, and flags for episode end and step success.

The environment owns the physics, observation features, rewards and action
limits. PPO handles sampling, episode resets, advantage estimation and
weight updates. Set `worlds`, `rolloutSteps`, `updates`, `epochs`, and
`seed` in the training model. To use the learned policy, call `PPO.policy`
with the saved weights and take its mean action.

See the [ReinforcementLearning library reference](../../library/reference.html?class=Rumoca.ReinforcementLearning)
for the Modelica interfaces and worked examples.
