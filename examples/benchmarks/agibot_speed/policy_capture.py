"""Capture RSL-RL's actual network evaluations during one untimed MJLab update."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

from contextlib import ExitStack
from functools import partial
from struct import pack

import numpy as np
import torch


def snapshot(tensor, shape):
    if tensor.dtype != torch.float32 or tensor.shape != shape:
        raise RuntimeError(f"Expected fp32 {shape}, got {tensor.dtype} {tensor.shape}")
    return tensor.detach().clone()


class ForwardCalls:
    def __init__(self, worlds, outputs, bootstrap):
        self.widths = (32, 512, 256, 128, outputs)
        self.batches = [worlds] * (24 + bootstrap) + [24 * worlds // 4] * 20
        self.calls = []

    def attach(self, stack, network):
        normalizer = network.obs_normalizer
        if normalizer.eps != 0.01 or len(network.mlp) != 7:
            raise RuntimeError("Expected pinned RSL-RL normalizer and four affine layers")
        stack.enter_context(normalizer.register_forward_hook(self.normalized))
        for index, layer in enumerate(network.mlp):
            if index % 2:
                if not isinstance(layer, torch.nn.ELU) or layer.alpha != 1.0 or layer.inplace:
                    raise RuntimeError("Expected out-of-place unit ELU")
            elif isinstance(layer, torch.nn.Linear):
                stack.enter_context(layer.register_forward_hook(partial(self.affine, index // 2)))
            else:
                raise RuntimeError(f"Unexpected RSL-RL layer {layer}")

    def normalized(self, module, inputs, output):
        size = (self.batches[len(self.calls)], 32)
        self.calls.append({
            "input": snapshot(inputs[0], size),
            "mean": snapshot(module.mean, (32,)),
            "std": snapshot(module.std, (32,)),
            "normalized": snapshot(output, size),
        })

    def affine(self, index, module, inputs, output):
        rows = self.batches[len(self.calls) - 1]
        width, out = self.widths[index:index + 2]
        call = self.calls[-1]
        # RSL-RL shares one ELU object across all three hidden layers.
        # The next Linear receives that layer's actual activation.
        if index:
            call[f"elu{index - 1}"] = snapshot(inputs[0], (rows, width))
        call[f"w{index}"] = snapshot(module.weight, (out, width))
        call[f"b{index}"] = snapshot(module.bias, (out,))
        call[f"affine{index}"] = snapshot(output, (rows, out))

    def write(self, path):
        if len(self.calls) != len(self.batches) or any(len(call) != 19 for call in self.calls):
            raise RuntimeError(f"Incomplete {path.name} capture ({len(self.calls)} forwards)")
        for index, call in enumerate(self.calls):
            directory = path / f"{index:03d}"
            directory.mkdir(parents=True)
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

    def attach(self, learner):
        if learner.num_learning_epochs != 5 or learner.num_mini_batches != 4:
            raise RuntimeError("Expected five PPO epochs of four minibatches each")
        self.actor.attach(self, learner.actor)
        self.critic.attach(self, learner.critic)

    def write(self, root):
        self.actor.write(root / "actor")
        self.critic.write(root / "critic")
        (root / "worlds.bin").write_bytes(pack("<I", self.worlds))
