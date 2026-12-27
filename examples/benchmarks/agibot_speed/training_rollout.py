"""Run the same PPO workload over two captured SONIC 089 physics graphs."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

import argparse
from contextlib import contextmanager, nullcontext
from copy import deepcopy
import ctypes as ct
import hashlib
from importlib.metadata import version
import json
from math import ceil
from pathlib import Path
from statistics import median
from time import perf_counter
import tomllib

import mujoco_warp as mjw
import torch
from rsl_rl.algorithms import PPO
from tensordict import TensorDict
import warp as wp

from cuda_replay import Kernel, dimensions, export_cuda, slot_range

SIGNALS = "Agibot089PolicySignals"


def tensor_pointer(tensor):
    return ct.c_uint64(tensor.data_ptr())


def signal_layout(cubin):
    if cubin.name == "policy_signals.cubin":
        table = tomllib.loads((cubin.parent / "generated/policy_signals_layout.toml").read_text())

        def slots(name, kind, size):
            start = table[name]
            if not 0 <= start <= table[f"{kind.lower()}_stride"] - size:
                raise RuntimeError(f"Out-of-bounds signal {name}")
            return slice(start, start + size)

        return table["y_stride"], table["p_stride"], table["workspace"], slots
    # Earlier external captures used the full layout manifest.
    manifest = json.loads(cubin.with_name("layout.json").read_text())
    layout = manifest["layout"]
    return (layout["y_scalars"], layout["p_scalars"], manifest["workspace_bytes"],
            lambda *args: slot_range(layout, *args))


class PolicySignals:
    """Exchange simulator arrays with the compiled Modelica policy signals."""

    def __init__(self, cubin, worlds, initial, motor_ids, joint_position, joint_velocity):
        y_stride, p_stride, workspace, slots = signal_layout(cubin)
        self.device = torch.device("cuda", wp.get_device().ordinal)
        self.y = torch.empty((worlds, y_stride), dtype=torch.float64, device=self.device)
        self.p = torch.empty((worlds, p_stride), dtype=torch.float64, device=self.device)
        self.status = torch.empty(worlds, dtype=torch.int32, device=self.device)
        self.workspace = torch.empty(worlds * workspace, dtype=torch.uint8, device=self.device)
        self.kernel = Kernel(cubin, f"{SIGNALS}_refresh_batch")
        self.launch = dimensions(ceil(worlds / 128), 128)
        self.inputs = {name: slots(name, "P", size) for name, size in (
            ("command", 3), ("rootQuat", 4), ("worldVelocity", 3), ("rootAngularVelocity", 3),
            ("jointPosition", 29), ("jointVelocity", 29), ("standingPosition", 29), ("action", 29),
            ("gaitTime", 1), ("rootHeight", 1),
        )}
        self.outputs = {name: slots(name, "Y", size) for name, size in (
            ("observation", 32), ("trainingReward", 1), ("terminal", 1), ("motorEffort", 29),
        )}
        self.lanes = (ct.c_int(self.y.shape[1]), ct.c_int(self.p.shape[1]), ct.c_int(worlds))
        self.motor_ids = torch.as_tensor(motor_ids, device=self.device, dtype=torch.long)
        self.joint_position = torch.as_tensor(joint_position, device=self.device, dtype=torch.long)
        self.joint_velocity = torch.as_tensor(joint_velocity, device=self.device, dtype=torch.long)
        self.pose = torch.tensor(initial.qpos, dtype=torch.float32, device=self.device)
        self.velocity = torch.tensor(initial.qvel, dtype=torch.float32, device=self.device)
        self.kernel.launch(dimensions(1, 1), (tensor_pointer(self.workspace),),
                           self.kernel.entry(f"{SIGNALS}_typed_workspace_attach"))
        self.kernel.launch(self.launch, (tensor_pointer(self.y), tensor_pointer(self.p), *self.lanes),
                           self.kernel.entry(f"{SIGNALS}_load_starts_batch"))
        self.p[:, self.inputs["standingPosition"]] = self.pose[self.joint_position]
        self.p[:, self.inputs["command"]] = torch.tensor([0.25, 0, 0], device=self.device)

    def evaluate(self, position, velocity, time, actions):
        for name, value in (
            ("rootQuat", position[:, 3:7]),
            ("worldVelocity", velocity[:, :3]),
            ("rootAngularVelocity", velocity[:, 3:6]),
            ("jointPosition", position.index_select(1, self.joint_position)),
            ("jointVelocity", velocity.index_select(1, self.joint_velocity)),
            ("gaitTime", time[:, None]),
            ("rootHeight", position[:, 2:3]),
            ("action", actions),
        ):
            self.p[:, self.inputs[name]].copy_(value)
        self.kernel.launch(self.launch, (ct.c_double(0), tensor_pointer(self.y), tensor_pointer(self.p),
                                         tensor_pointer(self.status), *self.lanes))

    def output(self, name):
        return self.y[:, self.outputs[name]].to(torch.float32)


class Sonic089Rollout:
    """An RSL PPO environment adapter for the existing Modelica task and CUDA graph."""

    num_actions = 29
    max_episode_length = 128

    def __init__(self, engine, data, graph, signals):
        self.engine, self.data, self.graph, self.signals = engine, data, graph, signals
        self.num_envs, self.device = data.nworld, signals.device
        self.position, self.velocity, self.time, self.controls = (
            wp.to_torch(array) for array in (data.qpos, data.qvel, data.time, data.ctrl))
        self.actions = torch.zeros((self.num_envs, self.num_actions), device=self.device)
        self.episode_length_buf = torch.zeros(self.num_envs, dtype=torch.int32, device=self.device)

    def reset_physics(self, mask):
        mjw.reset_data(self.engine, self.data, wp.from_torch(mask))

    def advance_physics(self):
        wp.capture_launch(self.graph)

    def reset(self, mask):
        """Reset selected lanes and return whether observations need a refresh."""
        self.reset_physics(mask)
        self.position.copy_(torch.where(mask[:, None], self.signals.pose, self.position))
        self.velocity.copy_(torch.where(mask[:, None], self.signals.velocity, self.velocity))
        self.episode_length_buf.masked_fill_(mask, 0)
        self.actions.masked_fill_(mask[:, None], 0)
        # This adapter submits a device mask without checking it on the host.
        return True

    def evaluate(self):
        self.signals.evaluate(self.position, self.velocity, self.time, self.actions)

    def observation(self):
        return TensorDict({"policy": self.signals.output("observation")}, batch_size=[self.num_envs])

    def step(self, action):
        self.actions.copy_(action.clamp(-1, 1))
        for _ in range(4):
            self.evaluate()
            self.controls.index_copy_(1, self.signals.motor_ids, self.signals.output("motorEffort"))
            self.advance_physics()
        self.evaluate()
        reward = self.signals.output("trainingReward").squeeze(-1)
        terminal = self.signals.output("terminal").squeeze(-1) > 0.5
        self.episode_length_buf.add_(1)
        timeout = (self.episode_length_buf >= self.max_episode_length) & ~terminal
        done = terminal | timeout
        if self.reset(done):
            self.evaluate()
        return self.observation(), reward, done, {"time_outs": timeout}, terminal


def rollout_configuration(steps):
    return {
        "num_steps_per_env": steps,
        "obs_groups": {"actor": ["policy"], "critic": ["policy"]},
        "multi_gpu": None,
        "algorithm": {"class_name": "PPO", "num_learning_epochs": 4, "num_mini_batches": 4,
                      "schedule": "fixed"},
        "actor": {"class_name": "MLPModel", "hidden_dims": [64, 64], "activation": "elu",
                  "distribution_cfg": {"class_name": "GaussianDistribution", "init_std": 0.25}},
        "critic": {"class_name": "MLPModel", "hidden_dims": [64, 64], "activation": "elu"},
    }


def parameters(network):
    return torch.cat([parameter.detach().reshape(-1) for parameter in network.parameters()])


class TrainingProfile:
    """CUDA stream intervals and NVTX ranges for the reference training phases."""

    def __init__(self):
        self.events = {}

    @contextmanager
    def phase(self, name):
        start = torch.cuda.Event(enable_timing=True)
        end = torch.cuda.Event(enable_timing=True)
        with torch.cuda.nvtx.range(name):
            start.record()
            try:
                yield
            finally:
                end.record()
                self.events.setdefault(name, []).append((start, end))

    def milliseconds(self):
        return {name: sum(start.elapsed_time(end) for start, end in records)
                for name, records in self.events.items()}


def allocate_adam(learner):
    """Prepare the reference's lazy Adam tensors without advancing an optimization step."""
    optimizer = learner.optimizer
    if type(optimizer) is not torch.optim.Adam or optimizer.state:
        raise RuntimeError("Expected a new torch.optim.Adam in the pinned RSL-RL learner")
    # Use PyTorch's own initializer with the same device, precision and flags
    # as the real update. Its private signature is checked by the pinned run.
    try:
        for group in optimizer.param_groups:
            for p in group["params"]:
                p.grad = torch.zeros_like(p)
            optimizer._init_group(group, [], [], [], [], [], [])
            for p in group["params"]:
                state = optimizer.state[p]
                if state["step"].item() or set(state) != {"step", "exp_avg", "exp_avg_sq"}:
                    raise RuntimeError("Unexpected initial Adam state")
                for key in ("exp_avg", "exp_avg_sq"):
                    if state[key].shape != p.shape or torch.count_nonzero(state[key]).item():
                        raise RuntimeError("Adam moment must start at zero for every parameter")
    finally:
        optimizer.zero_grad(set_to_none=True)


def train(environment, steps, updates, seed, learner_config=None, profile=None, *, capture=None,
          preallocate_adam=False):
    phase = profile.phase if profile is not None else lambda _: nullcontext()
    def synchronize():
        if environment.device.type == "cuda":
            torch.cuda.synchronize(environment.device)

    torch.manual_seed(seed)
    with torch.inference_mode():
        environment.reset(torch.ones(environment.num_envs, dtype=torch.bool, device=environment.device))
        environment.evaluate()
        observation = environment.observation()
    config = rollout_configuration(steps) if learner_config is None else deepcopy(learner_config)
    learner = PPO.construct_algorithm(observation, environment, config, str(environment.device))
    if preallocate_adam:
        allocate_adam(learner)
    if capture is not None:
        capture.attach(learner)
    clock = perf_counter if capture is None else lambda: 0.0
    before = {name: parameters(getattr(learner, name)) for name in ("actor", "critic")}
    losses, phases = [], []
    totals = torch.zeros(2, dtype=torch.float64, device=environment.device)
    synchronize()
    started = clock()
    for _ in range(updates):
        begin_rollout = clock()
        with torch.inference_mode():
            for _ in range(steps):
                with phase("policy inference"):
                    action = learner.act(observation)
                with phase("environment step"):
                    observation, reward, done, extras, terminal = environment.step(action)
                with phase("rollout storage"):
                    learner.process_env_step(observation, reward, done, extras)
                    totals[0].add_(reward.sum(dtype=torch.float64))
                    totals[1].add_(terminal.count_nonzero())
            with phase("compute returns"):
                learner.compute_returns(observation)
        synchronize()
        end_rollout = clock()
        with phase("PPO update"):
            losses.append(learner.update())
        synchronize()
        phases.append((end_rollout - begin_rollout, clock() - end_rollout))
    elapsed = clock() - started
    weights = {name: parameters(getattr(learner, name)) for name in before}
    changes = {name: (weights[name] - previous).abs().max().item() for name, previous in before.items()}
    if any(not torch.isfinite(value).all() for value in [*weights.values(), reward, observation["policy"]]):
        raise RuntimeError("Nonfinite AgiBot training result")
    if any(change <= 0 for change in changes.values()) or environment.signals.status.any():
        raise RuntimeError("The Modelica policy signals or a PPO network update failed")
    if capture is not None:
        return
    transitions = updates * steps * environment.num_envs
    return dict(transitions=transitions, training_wall_seconds=elapsed,
                transitions_per_wall_second=transitions / elapsed, rollout_and_update_seconds=phases,
                **({"phase_device_interval_ms": profile.milliseconds()} if profile else {}),
                last_losses=losses[-1], weight_change=changes, last_reward=reward.mean().item(),
                mean_reward=totals[0].item() / transitions, fall_resets=int(totals[1].item()),
                initial_weight_sha256={name: hashlib.sha256(value.cpu().numpy().tobytes()).hexdigest()
                                       for name, value in before.items()},
                weight_sha256={name: hashlib.sha256(value.cpu().numpy().tobytes()).hexdigest()
                               for name, value in weights.items()})


def train_pair(args, model, initial, engine, reference, candidate, reference_graph, rumoca_graph):
    config = args.training_config
    # SONIC's XML orders legs before the waist and arms. VelocityTask uses
    # waist and arms first, then legs. Head drives remain at their reset value.
    motor_ids = [*range(12, 29), *range(12)]
    joint_ids = model.actuator_trnid[motor_ids, 0]
    stream = torch.cuda.current_stream(wp.get_device().ordinal)
    with wp.ScopedStream(wp.stream_from_torch(stream)):
        signals = PolicySignals(args.training_signals, reference.nworld, initial, motor_ids,
                                model.jnt_qposadr[joint_ids], model.jnt_dofadr[joint_ids])
        try:
            cases = {label: Sonic089Rollout(engine, data, graph, signals) for label, data, graph in (
                ("mujoco-warp", reference, reference_graph), ("rumoca-substitutions", candidate, rumoca_graph),
            )}
            for environment in cases.values():
                train(environment, args.training_rollout_steps, 1, args.training_seed, config)
            results = {label: [] for label in cases}
            for pair in range(args.training_pairs):
                order = cases if pair % 2 == 0 else reversed(cases)
                for label in order:
                    result = train(cases[label], args.training_rollout_steps, args.training_updates, args.training_seed, config)
                    results[label].append(result)
        finally:
            stream.synchronize()
            signals.kernel.close()
    stock, generated = results.values()
    weights_match = [expected["weight_sha256"] == observed["weight_sha256"]
                     for expected, observed in zip(stock, generated, strict=True)]
    rates = {label: median(sample["transitions_per_wall_second"] for sample in samples)
             for label, samples in results.items()}
    return dict(model="SONIC 089", worlds=reference.nworld, physics_steps_per_transition=4,
                updates=args.training_updates, rollout_steps=args.training_rollout_steps, seed=args.training_seed,
                policy=rollout_configuration(args.training_rollout_steps) if config is None else config,
                reset_pose_sha256=hashlib.sha256(initial.qpos.tobytes() + initial.qvel.tobytes()).hexdigest(),
                signals_sha256=hashlib.sha256(args.training_signals.read_bytes()).hexdigest(),
                mujoco_warp_version=version("mujoco-warp"), rsl_rl_version=version("rsl-rl-lib"),
                device=torch.cuda.get_device_name(), results=results, median_transitions_per_wall_second=rates,
                actor_and_critic_bitwise_match=weights_match)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description="Compile the SONIC 089 Modelica policy signals for CUDA")
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--nvcc", default="nvcc")
    parser.add_argument("--sm", type=int, default=86)
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    directory = Path(__file__).resolve().parent
    print(export_cuda(args, directory / f"{SIGNALS}.mo", "agibot-policy-signals",
                      {"layout.json": (directory / "layout.json.jinja").read_text()}))
