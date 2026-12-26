"""Capture RSL-RL's actual network evaluations during one untimed MJLab update."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

from contextlib import ExitStack
from functools import partial
from itertools import chain
from struct import pack
from unittest.mock import patch

import numpy as np
import torch
import warp as wp


def snapshot(tensor, shape):
    if tensor.dtype != torch.float32 or tensor.shape != shape:
        raise RuntimeError(f"Expected fp32 {shape}, got {tensor.dtype} {tensor.shape}")
    return tensor.detach().clone()


def save_floats(directory, tensors):
    for name, tensor in tensors.items():
        values = np.ascontiguousarray(tensor.cpu().numpy(), dtype="<f4")
        if not np.isfinite(values).all():
            raise RuntimeError(f"Nonfinite {directory}/{name}")
        values.tofile(directory / f"{name}.bin")


def require_match(actual, expected, label):
    if not torch.equal(actual.view(torch.int32), expected.view(torch.int32)):
        raise RuntimeError(f"Bitwise mismatch in {label}")


def normalizer_state(module, expected_count, width=32):
    if module.count.dtype != torch.int64 or module.count.ndim != 0:
        raise RuntimeError("Expected a scalar int64 observation count")
    count = module.count.item()
    if count != expected_count:
        raise RuntimeError(f"Expected {expected_count} normalized observations, got {count}")
    state = {}
    for key, initial in (("mean", 0), ("var", 1), ("std", 1)):
        value = snapshot(getattr(module, f"_{key}").squeeze(0), (width,))
        if not count:
            require_match(value, torch.full_like(value, initial), f"initial normalizer {key}")
        state[key] = value
    return state, count


class PhysicsCapture:
    """Copy raw graph inputs and outputs on the simulation's current stream."""

    state = ("qpos", "qvel", "time", "qacc_warmstart")
    diagnostics = ("solver_niter", "nefc", "overflow")
    stages = {"xpos": (47, 3), "xquat": (47, 4), "M": (654,),
              "qfrc_smooth": (61,), "qacc_smooth": (61,), "qfrc_constraint": (61,)}

    def __init__(self, data, worlds, deterministic):
        self.deterministic = deterministic
        self.views = {}
        self.frames = {}
        self.tick = 0
        shapes = {"qpos": (68,), "qvel": (61,), "qacc_warmstart": (61,), "ctrl": (31,), **self.stages}
        for key in (*self.state, "ctrl", *self.diagnostics, *self.stages):
            view = wp.to_torch(getattr(data, key))
            shape = (worlds, *shapes.get(key, ()))
            dtype = torch.int32 if key in self.diagnostics else torch.float32
            if view.shape != shape or view.dtype != dtype:
                raise RuntimeError(f"Unexpected Warp {key}: {view.dtype} {view.shape}")
            self.views[key] = view
            count = 97 if key in self.state else 96
            # A full-width rollout would consume another 4 GiB on the GPU.
            # These reference-only copies run outside any training timer.
            device = "cpu" if worlds > 32 else view.device
            self.frames[key] = view.new_empty((count, *shape), device=device)

    def record(self, fields, index):
        for key in fields:
            self.frames[key][index].copy_(self.views[key])

    def advance(self, original):
        if self.tick == 0:
            self.record(self.state, 0)
        self.record(("ctrl",), self.tick)
        original()
        self.record((*self.diagnostics, *self.stages), self.tick)
        self.tick += 1
        self.record(self.state, self.tick)

    def write(self, path, dones):
        if self.tick != 96 or dones.any():
            raise RuntimeError("Expected 96 uninterrupted MJLab physics ticks with no resets")
        self.write_frames(path)

    def write_frames(self, path):
        if self.tick != 96:
            raise RuntimeError("Expected every physics tick of the rollout")
        path.mkdir()
        save_floats(path, {key: self.frames[key] for key in (*self.state, "ctrl", *self.stages)})
        for key in self.diagnostics:
            values = np.ascontiguousarray(self.frames[key].cpu().numpy(), dtype="<i4")
            values.tofile(path / f"{key}.bin")
        (path / "deterministic.bin").write_bytes(pack("<B", self.deterministic))


class Rollout:
    """Chronological storage plus the permutation used to gather all PPO epochs."""

    def __init__(self, worlds, groups=(("policy", 32), ("policy", 32)), actions=29):
        self.worlds = worlds
        self.groups = groups
        self.actions = actions
        self.states = []
        self.permutation = None

    def sample(self, distribution, original):
        if len(self.states) < 24:
            device = distribution.mean.device
            state = torch.cuda.get_rng_state(device) if device.type == "cuda" else torch.get_rng_state()
            self.states.append(state)
        return original()

    def randperm(self, original, *args, **kwargs):
        if self.permutation is not None:
            raise RuntimeError("Unexpected second PPO permutation")
        indices = original(*args, **kwargs)
        self.permutation = indices.detach().clone()
        return indices

    def batches(self, storage, iterator):
        shape = (24, self.worlds)
        self.observations = {
            name: snapshot(storage.observations[group], (*shape, width))
            for name, (group, width) in zip(("actor", "critic"), self.groups, strict=True)
        }
        self.data = {
            "rewards": snapshot(storage.rewards.squeeze(-1), shape),
            "dones": snapshot(storage.dones.squeeze(-1).float(), shape),
            "returns": snapshot(storage.returns.squeeze(-1), shape),
            "advantages": snapshot(storage.advantages.squeeze(-1), shape),
            "old_log_prob": snapshot(storage.actions_log_prob.squeeze(-1), shape),
            "actions": snapshot(storage.actions, (*shape, self.actions)),
        }
        # RSL-RL draws once, lazily when the first minibatch is requested.
        with patch.object(torch, "randperm", partial(self.randperm, torch.randperm)):
            first = next(iterator)
        return chain((first,), iterator)

    def noise(self, actor):
        # torch.normal(mean, std) fills a contiguous output with standard
        # normals, then multiplies by std and adds mean in separate operations.
        actions = self.data["actions"]
        generator = torch.Generator(device=actions.device)
        noise = torch.empty_like(actions)
        for state, output in zip(self.states, noise, strict=True):
            generator.set_state(state)
            output.normal_(generator=generator)
        mean = torch.stack([call["affine3"] for call in actor.calls[:24]])
        scale = torch.stack([call["std_param"] for call in actor.calls[:24]])
        require_match(noise * scale[:, None, :] + mean, actions, "replayed Gaussian actions")
        return noise

    def check_batches(self, source, records, key):
        shuffled = source.flatten(0, 1).index_select(0, self.permutation)
        for epoch in range(5):
            actual = torch.cat([call[key] for call in records[4 * epoch:4 * epoch + 4]])
            require_match(actual.reshape_as(shuffled), shuffled, f"{key} permutation in epoch {epoch}")

    def write(self, path, actor, critic, inputs):
        if self.permutation is None or self.permutation.shape != (24 * self.worlds,):
            raise RuntimeError("Expected one complete PPO permutation")
        indices = self.permutation.cpu().numpy()
        if not np.array_equal(np.sort(indices), np.arange(24 * self.worlds)):
            raise RuntimeError("Invalid PPO permutation")
        for name, network in (("actor", actor), ("critic", critic)):
            chronological = torch.stack([call["input"] for call in network.calls[:24]])
            require_match(chronological, self.observations[name], f"{name} observations vs storage")
            self.check_batches(self.observations[name], network.calls[network.rollout:], "input")
        for key in ("actions", "returns", "advantages", "old_log_prob"):
            self.check_batches(self.data[key], inputs, key)
        self.data["noise"] = self.noise(actor)
        path.mkdir()
        for name, network in (("actor", actor), ("critic", critic)):
            state, count = normalizer_state(network.normalizer, network.initial_count + 24 * self.worlds,
                                            network.widths[0])
            save_floats(path, {f"{name}_{key}": value for key, value in state.items()})
            (path / f"{name}_count.bin").write_bytes(pack("<q", count))
        save_floats(path, self.data)
        np.ascontiguousarray(indices, dtype="<u4").tofile(path / "permutation.bin")


def gradient(call, name, grad):
    key = f"grad_{name}"
    if key in call:
        raise RuntimeError(f"Multiple backward calls for {name}")
    call[key] = snapshot(grad, call[name].shape)


def activation(call, name, tensor, shape):
    call[name] = snapshot(tensor, shape)
    if tensor.requires_grad:
        # Only hold the detached destination, never the computation graph.
        tensor.register_hook(partial(gradient, call, name))


class ForwardCalls:
    def __init__(self, worlds, outputs, bootstrap, inputs=32):
        self.widths = (inputs, 512, 256, 128, outputs)
        self.rollout = 24 + bootstrap
        self.batches = [worlds] * self.rollout + [24 * worlds // 4] * 20
        self.calls = []
        self.parameters = {}

    def attach(self, stack, network, resumed=False):
        normalizer = network.obs_normalizer
        if normalizer.eps != 0.01 or len(network.mlp) != 7:
            raise RuntimeError("Expected pinned RSL-RL normalizer and four affine layers")
        self.initial_count = normalizer.count.item() if resumed else 0
        if resumed and self.initial_count <= 0:
            raise RuntimeError("Expected saved observation statistics")
        self.initial_stats, _ = normalizer_state(normalizer, self.initial_count, self.widths[0])
        self.normalizer = normalizer
        stack.enter_context(normalizer.register_forward_hook(self.normalized))
        if self.widths[-1] > 1:
            self.parameters["std_param"] = network.distribution.std_param
        for index, layer in enumerate(network.mlp):
            if index % 2:
                if not isinstance(layer, torch.nn.ELU) or layer.alpha != 1.0 or layer.inplace:
                    raise RuntimeError("Expected out-of-place unit ELU")
            elif isinstance(layer, torch.nn.Linear):
                stack.enter_context(layer.register_forward_hook(partial(self.affine, index // 2)))
                self.parameters[f"w{index // 2}"] = layer.weight
                self.parameters[f"b{index // 2}"] = layer.bias
            else:
                raise RuntimeError(f"Unexpected RSL-RL layer {layer}")
        if list(map(id, self.parameters.values())) != list(map(id, network.parameters())):
            raise RuntimeError("Unexpected RSL-RL parameter ordering")
        stack.callback(self.parameters.clear)
        for name, parameter in self.parameters.items():
            stack.enter_context(parameter.register_hook(partial(self.parameter_gradient, name)))

    def parameter_gradient(self, name, grad):
        gradient(self.calls[-1], name, grad)

    def normalized(self, module, inputs, output):
        size = (self.batches[len(self.calls)], self.widths[0])
        self.calls.append({
            "input": snapshot(inputs[0], size),
            "mean": snapshot(module.mean, (self.widths[0],)),
            "std": snapshot(module.std, (self.widths[0],)),
            "normalized": snapshot(output, size),
        })
        if "std_param" in self.parameters:
            self.calls[-1]["std_param"] = snapshot(self.parameters["std_param"], (self.widths[-1],))

    def affine(self, index, module, inputs, output):
        rows = self.batches[len(self.calls) - 1]
        width, out = self.widths[index:index + 2]
        call = self.calls[-1]
        # RSL-RL shares one ELU object across all three hidden layers.
        # The next Linear receives that layer's actual activation.
        if index:
            activation(call, f"elu{index - 1}", inputs[0], (rows, width))
        call[f"w{index}"] = snapshot(module.weight, (out, width))
        call[f"b{index}"] = snapshot(module.bias, (out,))
        activation(call, f"affine{index}", output, (rows, out))

    def before_step(self, index):
        if len(self.calls) != self.rollout + index + 1:
            raise RuntimeError("Optimizer step does not follow one actor and critic minibatch")
        call = self.calls[-1]
        for name, parameter in self.parameters.items():
            call[f"clipped_{name}"] = snapshot(parameter.grad, parameter.shape)

    def after_step(self, optimizer):
        call = self.calls[-1]
        for name, parameter in self.parameters.items():
            state = optimizer.state[parameter]
            call[f"first_{name}"] = snapshot(state["exp_avg"], parameter.shape)
            call[f"second_{name}"] = snapshot(state["exp_avg_sq"], parameter.shape)
            call[f"updated_{name}"] = snapshot(parameter, parameter.shape)

    def write(self, path, rates):
        if len(self.calls) != len(self.batches):
            raise RuntimeError(f"Incomplete {path.name} capture ({len(self.calls)} forwards)")
        actor = self.widths[-1] > 1
        # Each minibatch has seven activation gradients and five tensors
        # per trainable parameter, plus the actor's seven sampled PPO inputs.
        backward = 7 + 5 * (8 + actor) + 7 * actor
        for index, call in enumerate(self.calls):
            directory = path / f"{index:03d}"
            expected = 19 + actor + (backward if index >= self.rollout else 0)
            if len(call) != expected:
                raise RuntimeError(f"Incomplete {directory}: expected {expected} tensors, got {len(call)}")
            directory.mkdir(parents=True)
            if index >= self.rollout:
                (directory / "lr.bin").write_bytes(pack("<d", rates[index - self.rollout]))
            save_floats(directory, call)


class PolicyCapture(ExitStack):
    def __init__(self, worlds, groups=(("policy", 32), ("policy", 32)), actions=29):
        super().__init__()
        self.worlds = worlds
        self.actor = ForwardCalls(worlds, actions, bootstrap=False, inputs=groups[0][1])
        self.critic = ForwardCalls(worlds, 1, bootstrap=True, inputs=groups[1][1])
        self.rollout = Rollout(worlds, groups, actions)
        self.physics = None
        self.rates = []
        self.inputs = []

    def watch_physics(self, environment, deterministic):
        self.physics = PhysicsCapture(environment.data, self.worlds, deterministic)
        advance = partial(self.physics.advance, environment.advance_physics)
        self.enter_context(patch.object(environment, "advance_physics", advance))

    def attach(self, learner, resumed=False):
        if learner.num_learning_epochs != 5 or learner.num_mini_batches != 4:
            raise RuntimeError("Expected five PPO epochs of four minibatches each")
        if learner.normalize_advantage_per_mini_batch or learner.symmetry:
            raise RuntimeError("Expected unchanged PPO minibatch inputs")
        if not isinstance(learner.optimizer, torch.optim.Adam) or len(learner.optimizer.param_groups) != 1:
            raise RuntimeError("Expected one shared Adam parameter group")
        self.actor.attach(self, learner.actor, resumed)
        self.critic.attach(self, learner.critic, resumed)
        self.enter_context(learner.optimizer.register_step_pre_hook(self.before_step))
        self.enter_context(learner.optimizer.register_step_post_hook(self.after_step))
        distribution = learner.actor.distribution
        sampler = partial(self.rollout.sample, distribution, distribution.sample)
        self.enter_context(patch.object(distribution, "sample", sampler))
        original = learner.storage.mini_batch_generator
        batches = partial(self.batches, learner.storage, original)
        self.enter_context(patch.object(learner.storage, "mini_batch_generator", batches))

    def batches(self, storage, original, *args, **kwargs):
        rows = self.worlds * 24 // 4
        for batch in self.rollout.batches(storage, original(*args, **kwargs)):
            mean, std = batch.old_distribution_params
            self.inputs.append({
                "actions": snapshot(batch.actions, (rows, self.rollout.actions)),
                "advantages": snapshot(batch.advantages, (rows, 1)),
                "returns": snapshot(batch.returns, (rows, 1)),
                "old_values": snapshot(batch.values, (rows, 1)),
                "old_log_prob": snapshot(batch.old_actions_log_prob, (rows, 1)),
                "old_mean": snapshot(mean, (rows, self.rollout.actions)),
                "old_std": snapshot(std, (rows, self.rollout.actions)),
            })
            yield batch

    def before_step(self, optimizer, args, kwargs):
        # RSL-RL clips actor and critic separately immediately before Adam.
        lr = optimizer.param_groups[0]["lr"]
        if not np.isfinite(lr) or lr <= 0:
            raise RuntimeError("Invalid Adam learning rate")
        self.actor.before_step(len(self.rates))
        self.critic.before_step(len(self.rates))
        self.rates.append(lr)

    def after_step(self, optimizer, args, kwargs):
        self.actor.after_step(optimizer)
        self.critic.after_step(optimizer)

    def write(self, root):
        if len(self.rates) != 20 or len(self.inputs) != 20:
            raise RuntimeError("Expected 20 captured Adam steps and PPO minibatches")
        if self.physics is not None:
            self.physics.write(root / "physics", self.rollout.data["dones"])
        self.rollout.write(root / "rollout", self.actor, self.critic, self.inputs)
        for call, inputs in zip(self.actor.calls[self.actor.rollout:], self.inputs, strict=True):
            call.update(inputs)
        self.actor.write(root / "actor", self.rates)
        self.critic.write(root / "critic", self.rates)
        (root / "worlds.bin").write_bytes(pack("<I", self.worlds))
