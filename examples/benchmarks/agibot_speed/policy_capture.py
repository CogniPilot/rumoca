"""Capture RSL-RL's actual network evaluations during one untimed MJLab update."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

from contextlib import ExitStack
from functools import partial
from struct import pack
from unittest.mock import patch

import numpy as np
import torch


def snapshot(tensor, shape):
    if tensor.dtype != torch.float32 or tensor.shape != shape:
        raise RuntimeError(f"Expected fp32 {shape}, got {tensor.dtype} {tensor.shape}")
    return tensor.detach().clone()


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
    def __init__(self, worlds, outputs, bootstrap):
        self.widths = (32, 512, 256, 128, outputs)
        self.rollout = 24 + bootstrap
        self.batches = [worlds] * self.rollout + [24 * worlds // 4] * 20
        self.calls = []
        self.parameters = {}

    def attach(self, stack, network):
        normalizer = network.obs_normalizer
        if normalizer.eps != 0.01 or len(network.mlp) != 7:
            raise RuntimeError("Expected pinned RSL-RL normalizer and four affine layers")
        stack.enter_context(normalizer.register_forward_hook(self.normalized))
        if self.widths[-1] == 29:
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
        size = (self.batches[len(self.calls)], 32)
        self.calls.append({
            "input": snapshot(inputs[0], size),
            "mean": snapshot(module.mean, (32,)),
            "std": snapshot(module.std, (32,)),
            "normalized": snapshot(output, size),
        })
        if "std_param" in self.parameters:
            self.calls[-1]["std_param"] = snapshot(self.parameters["std_param"], (29,))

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
        actor = self.widths[-1] == 29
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
            for name, tensor in call.items():
                values = np.ascontiguousarray(tensor.cpu().numpy(), dtype="<f4")
                if not np.isfinite(values).all():
                    raise RuntimeError(f"Nonfinite {directory}/{name}")
                values.tofile(directory / f"{name}.bin")


class PolicyCapture(ExitStack):
    def __init__(self, worlds):
        super().__init__()
        self.worlds = worlds
        self.actor = ForwardCalls(worlds, 29, bootstrap=False)
        self.critic = ForwardCalls(worlds, 1, bootstrap=True)
        self.rates = []
        self.inputs = []

    def attach(self, learner):
        if learner.num_learning_epochs != 5 or learner.num_mini_batches != 4:
            raise RuntimeError("Expected five PPO epochs of four minibatches each")
        if learner.normalize_advantage_per_mini_batch or learner.symmetry:
            raise RuntimeError("Expected unchanged PPO minibatch inputs")
        if not isinstance(learner.optimizer, torch.optim.Adam) or len(learner.optimizer.param_groups) != 1:
            raise RuntimeError("Expected one shared Adam parameter group")
        self.actor.attach(self, learner.actor)
        self.critic.attach(self, learner.critic)
        self.enter_context(learner.optimizer.register_step_pre_hook(self.before_step))
        self.enter_context(learner.optimizer.register_step_post_hook(self.after_step))
        original = learner.storage.mini_batch_generator
        self.enter_context(patch.object(learner.storage, "mini_batch_generator", partial(self.batches, original)))

    def batches(self, original, *args, **kwargs):
        rows = self.worlds * 24 // 4
        for batch in original(*args, **kwargs):
            mean, std = batch.old_distribution_params
            self.inputs.append({
                "actions": snapshot(batch.actions, (rows, 29)),
                "advantages": snapshot(batch.advantages, (rows, 1)),
                "returns": snapshot(batch.returns, (rows, 1)),
                "old_values": snapshot(batch.values, (rows, 1)),
                "old_log_prob": snapshot(batch.old_actions_log_prob, (rows, 1)),
                "old_mean": snapshot(mean, (rows, 29)),
                "old_std": snapshot(std, (rows, 29)),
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
        for call, inputs in zip(self.actor.calls[self.actor.rollout:], self.inputs, strict=True):
            call.update(inputs)
        self.actor.write(root / "actor", self.rates)
        self.critic.write(root / "critic", self.rates)
        (root / "worlds.bin").write_bytes(pack("<I", self.worlds))
