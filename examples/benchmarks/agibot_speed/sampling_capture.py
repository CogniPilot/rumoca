"""Record MJLab's CUDA draws and PPO shuffles during uninterrupted, untimed training."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

from contextlib import ExitStack
from functools import partial
from itertools import chain
from struct import pack
from unittest.mock import patch

import numpy as np
import torch

from policy_capture import PhysicsCapture, Rollout, normalizer_state, require_match, save_floats, snapshot


def append_tensor(path, tensor, shape, dtype="<f4"):
    if tensor.shape != shape or (dtype == "<f4" and tensor.dtype != torch.float32):
        raise RuntimeError(f"Unexpected {path.name} layout: {tensor.dtype} {tensor.shape}")
    values = np.ascontiguousarray(tensor.detach().cpu().numpy(), dtype=dtype)
    if not np.isfinite(values).all():
        raise RuntimeError(f"Nonfinite values in {path.name}")
    with path.open("ab") as stream:
        values.tofile(stream)


def network_parameters(name, network):
    parameters = {"std_param": network.distribution.std_param} if name == "actor" else {}
    for index in range(4):
        layer = network.mlp[2 * index]
        parameters[f"w{index}"] = layer.weight
        parameters[f"b{index}"] = layer.bias
    if list(map(id, parameters.values())) != list(map(id, network.parameters())):
        raise RuntimeError(f"Unexpected {name} parameter ordering")
    return parameters


def save_network(root, name, network, optimizer, steps, observations):
    directory = root / name
    directory.mkdir()
    for key, parameter in network_parameters(name, network).items():
        state = optimizer.state[parameter]
        if state["step"].item() != steps:
            raise RuntimeError(f"Incomplete Adam updates for {name} {key}")
        save_floats(directory, {
            f"updated_{key}": snapshot(parameter, parameter.shape),
            f"first_{key}": snapshot(state["exp_avg"], parameter.shape),
            f"second_{key}": snapshot(state["exp_avg_sq"], parameter.shape),
        })
    rate = optimizer.param_groups[0]["lr"]
    if not np.isfinite(rate) or rate <= 0:
        raise RuntimeError("Invalid final Adam learning rate")
    (directory / "lr.bin").write_bytes(pack("<d", rate))
    state, count = normalizer_state(network.obs_normalizer, observations)
    save_floats(root, {f"{name}_{key}": value for key, value in state.items()})
    (root / f"{name}_count.bin").write_bytes(pack("<q", count))


class SamplingCapture(ExitStack):
    def __init__(self, root, worlds, updates, deterministic):
        super().__init__()
        self.root = root
        self.worlds = worlds
        self.updates = updates
        self.deterministic = deterministic
        self.completed = 0
        self.states = []
        self.physics = None
        self.bootstrap = None

    def watch_physics(self, environment):
        self.physics = PhysicsCapture(environment.data, self.worlds, self.deterministic)
        advance = partial(self.physics.advance, environment.advance_physics)
        self.enter_context(patch.object(environment, "advance_physics", advance))

    def attach(self, learner):
        if learner.num_learning_epochs != 5 or learner.num_mini_batches != 4:
            raise RuntimeError("Expected five PPO epochs of four minibatches each")
        if not isinstance(learner.optimizer, torch.optim.Adam) or len(learner.optimizer.param_groups) != 1:
            raise RuntimeError("Expected one shared Adam parameter group")
        if not self.deterministic:
            # Keep the actual inputs to the learner even when the atomic physics
            # trace is not repeatable. These copies never run in a timed sample.
            for name in ("actor", "critic"):
                network = getattr(learner, name)
                normalizer_state(network.obs_normalizer, 0)
                directory = self.root / "initial" / name
                directory.mkdir(parents=True)
                save_floats(directory, {k: v.detach() for k, v in network_parameters(name, network).items()})
            returns = partial(self.compute_returns, learner.compute_returns)
            self.enter_context(patch.object(learner, "compute_returns", returns))
        distribution = learner.actor.distribution
        sampler = partial(self.sample, distribution, distribution.sample)
        self.enter_context(patch.object(distribution, "sample", sampler))
        batches = partial(self.batches, learner.storage, learner.storage.mini_batch_generator)
        self.enter_context(patch.object(learner.storage, "mini_batch_generator", batches))
        self.enter_context(patch.object(learner, "update", partial(self.update, learner, learner.update)))

    def compute_returns(self, original, observation):
        self.bootstrap = snapshot(observation["policy"], (self.worlds, 32))
        return original(observation)

    def update(self, learner, original):
        # RSL-RL updates both observation normalizers after the last Adam step.
        losses = original()
        root = self.root / f"update-{self.completed:03d}"
        for name in ("actor", "critic"):
            save_network(root, name, getattr(learner, name), learner.optimizer,
                         self.completed * 20, self.completed * 24 * self.worlds)
        values = [losses[key] for key in ("value", "surrogate", "entropy")]
        if not np.isfinite(values).all():
            raise RuntimeError("Nonfinite PPO losses")
        (root / "losses.bin").write_bytes(pack("<3d", *values))
        return losses

    def sample(self, distribution, original):
        # Each PPO minibatch draws actions too, even though the loss uses stored actions.
        rows = self.worlds if len(self.states) % 44 < 24 else 6 * self.worlds
        mean = distribution.mean
        if not mean.is_cuda or mean.dtype != torch.float32 or mean.shape != (rows, 29):
            raise RuntimeError("Unexpected stochastic actor layout")
        generator = torch.cuda.default_generators[mean.device.index]
        self.states.append((generator.initial_seed(), generator.get_offset()))
        return original()

    def record_rollout(self, storage):
        if len(self.states) != 44 * self.completed + 24:
            raise RuntimeError("Expected 24 actor draws before PPO")
        # Replay only the rollout draws, without advancing the learner's RNG.
        generator = torch.Generator(device=storage.actions.device)
        noise = torch.empty_like(storage.actions)
        for (seed, offset), output in zip(self.states[-24:], noise, strict=True):
            generator.manual_seed(seed)
            generator.set_offset(offset)
            output.normal_(generator=generator)
        mean, std = storage.distribution_params
        require_match(noise * std + mean, storage.actions, "replayed Gaussian actions")
        shape = (24, self.worlds)
        root = self.root / f"update-{self.completed+1:03d}"
        root.mkdir()
        if self.physics is not None:
            self.physics.write_frames(root / "physics")
            self.physics.tick = 0
        elif not self.deterministic:
            history = snapshot(storage.observations["policy"], (*shape, 32))
            if self.bootstrap is None:
                raise RuntimeError("Missing bootstrap observation")
            save_floats(root, {"observations": torch.cat((history, self.bootstrap.unsqueeze(0)))})
            self.bootstrap = None
        (root / "worlds.bin").write_bytes(pack("<I", self.worlds))
        save_floats(root, {
            "actions": storage.actions,
            "old_log_prob": storage.actions_log_prob,
            "returns": storage.returns,
            "advantages": storage.advantages,
        })
        append_tensor(self.root / "noise.bin", noise, (*shape, 29))
        append_tensor(self.root / "rewards.bin", storage.rewards.squeeze(-1), shape)
        append_tensor(self.root / "dones.bin", storage.dones.squeeze(-1).float(), shape)

    def batches(self, storage, original, *args, **kwargs):
        self.record_rollout(storage)
        iterator = original(*args, **kwargs)
        rollout = Rollout(self.worlds)
        with patch.object(torch, "randperm", partial(rollout.randperm, torch.randperm)):
            first = next(iterator)
        indices = rollout.permutation
        count = 24 * self.worlds
        if indices is None or not np.array_equal(np.sort(indices.cpu().numpy()), np.arange(count)):
            raise RuntimeError("Expected one complete PPO permutation")
        append_tensor(self.root / "permutation.bin", indices, (count,), "<u4")
        shuffled = storage.actions.flatten(0, 1).index_select(0, indices).chunk(4)
        for i, batch in enumerate(chain((first,), iterator)):
            require_match(batch.actions, shuffled[i % 4], "PPO permutation")
            yield batch
        self.completed += 1
        if len(self.states) != 44 * self.completed:
            raise RuntimeError("Expected 20 more actor draws during PPO")

    def finish(self):
        if self.completed != self.updates or any(
            not (self.root / f"update-{i+1:03d}" / "losses.bin").is_file() for i in range(self.updates)
        ):
            raise RuntimeError("Incomplete MJLab sampling capture")
        states = np.asarray(self.states, dtype="<u8").reshape(self.updates, 44, 2)
        states.tofile(self.root / "states.bin")
        transitions = self.updates * 24 * self.worlds
        for name, width in (("noise", 29), ("permutation", 1), ("rewards", 1), ("dones", 1)):
            if (self.root / f"{name}.bin").stat().st_size != transitions * width * 4:
                raise RuntimeError(f"Incomplete sampling buffer: {name}")
        (self.root / "worlds.bin").write_bytes(pack("<I", self.worlds))
        (self.root / "updates.bin").write_bytes(pack("<I", self.updates))
        (self.root / "deterministic.bin").write_bytes(pack("<B", self.deterministic))
