# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Convert a native learner checkpoint for Pollen's external evaluation tools.

closed_loop.py reads only the actor. The stock MJLab evaluator also loads the
critic, Adam and curriculum counter, so preserve those from the same update.
Continue native training from the original directory, which also carries the
learner's Philox stream. The plant state is separate.
"""

import argparse
from collections import OrderedDict
import json
from math import prod
from pathlib import Path
import struct
import sys

import torch


def tensor(directory, name, shape):
    path = directory / f"{name}.bin"
    expected = prod(shape) * 4
    if path.stat().st_size != expected:
        raise ValueError(f"Expected {expected} bytes for {path}")
    data = torch.frombuffer(bytearray(path.read_bytes()), dtype=torch.float32).reshape(shape)
    if not torch.isfinite(data).all():
        raise ValueError(f"Nonfinite {path}")
    return data


def network(directory, inputs, outputs, rows, steps, parameters, moments):
    count, = struct.unpack("<q", (directory / "count.bin").read_bytes())
    if count != rows:
        raise ValueError(f"Inconsistent observation count in {directory}, expected {rows}")
    state = OrderedDict()
    for field in ("mean", "var", "std"):
        data = tensor(directory, field, (1, inputs))
        if field != "mean" and (data < 0).any():
            raise ValueError(f"Negative observation {field} in {directory}")
        state[f"obs_normalizer._{field}"] = data
    state["obs_normalizer.count"] = torch.tensor(count, dtype=torch.int64)

    def parameter(key, name, shape):
        data = tensor(directory, f"updated_{name}", shape)
        first = tensor(directory, f"first_{name}", shape)
        second = tensor(directory, f"second_{name}", shape)
        if (second < 0).any():
            raise ValueError(f"Negative second moment for {directory}/{name}")
        if steps:
            moments[len(parameters)] = {
                "step": torch.tensor(steps, dtype=torch.float32),
                "exp_avg": first,
                "exp_avg_sq": second,
            }
        parameters.append(data)
        state[key] = data

    # RSL-RL registers the distribution before the actor MLP, then the critic.
    if outputs != 1:
        parameter("distribution.std_param", "std_param", (outputs,))
        if (state["distribution.std_param"] <= 0).any():
            raise ValueError("Invalid action standard deviation")
    width = inputs
    for i, size in enumerate((512, 256, 128, outputs)):
        parameter(f"mlp.{2*i}.weight", f"w{i}", (size, width))
        parameter(f"mlp.{2*i}.bias", f"b{i}", (size,))
        width = size
    return state


def export(directory):
    if sys.byteorder != "little":
        raise ValueError("Pollen CUDA checkpoints require a little-endian host")
    meta = json.loads((directory / "learner.json").read_text())
    worlds, actor, critic, actions = meta["shape"]
    update = meta["update"]
    if (meta["rsl_version"] != 50001 or (actor, critic, actions) not in ((65, 80, 15), (61, 76, 14))
            or type(worlds) is not int or not 1 <= worlds <= 8192
            or type(update) is not int or not 0 <= update * worlds * 24 <= 0xFFFFFFFF):
        raise ValueError("Expected a Pollen RSL-RL 5.0.1 learner checkpoint")
    rate, = struct.unpack("<d", (directory / "rate.bin").read_bytes())
    if not 1e-5 <= rate <= 1e-2:
        raise ValueError("Invalid adaptive learning rate")
    # Native checkpoints occur only after all five epochs of four minibatches.
    decisions = update * 24
    parameters, moments = [], {}
    args = decisions * worlds, update * 20, parameters, moments
    actor_state = network(directory / "actor", actor, actions, *args)
    critic_state = network(directory / "critic", critic, 1, *args)
    optimizer = torch.optim.Adam(parameters, lr=rate).state_dict()
    optimizer["state"] = moments
    return {
        "actor_state_dict": actor_state,
        "critic_state_dict": critic_state,
        "optimizer_state_dict": optimizer,
        "iter": update - 1,
        "infos": {"env_state": {"common_step_counter": decisions}},
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("checkpoint", type=Path, help="Native Learner.save directory")
    parser.add_argument("output", type=Path, help="New Pollen .pt file")
    args = parser.parse_args()
    data = export(args.checkpoint)
    with args.output.open("xb") as output:
        torch.save(data, output)


if __name__ == "__main__":
    main()
