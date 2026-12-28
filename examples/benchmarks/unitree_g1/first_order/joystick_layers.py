# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""External comparison only. Trace the first BF16 policy evaluation layer by layer."""

from pathlib import Path
import sys

import jax
import jax.numpy as jnp
import numpy as np
from nablapo.core.trainer import jax_setup
from nablapo.nets.mlp import _linear

from joystick_policy import main


def trace(out, n):
    jax_setup()
    weights = np.fromfile(out / "actor_weights.bin", "<f4")
    first = np.fromfile(out / "initial.bin", "<f4").reshape(n, 304)
    history = np.tile(first[:, -93:], (1, 10))
    goal = np.fromfile(out / "goal.bin", "<f4", n * 8).reshape(n, 8)
    required = np.fromfile(out / "policy.bin", "<f4", n * 29).reshape(n, 29)

    def evaluate(params, obs, commands):
        offset = 0
        x = commands
        packed = []
        for network in ((8, 2048, 1024, 512, 256, 32), (962, 2048, 1024, 512, 256, 29)):
            for index, (k, m) in enumerate(zip(network, network[1:])):
                packed.append(x.astype(jnp.bfloat16))
                end = offset + k * m
                w = params[offset:end].reshape(k, m)
                b = params[end:end + m]
                offset = end + m
                x = _linear(x, w, b, "bf16x")
                if index < len(network) - 2:
                    x = jax.nn.elu(x)
            if network[0] == 8:
                x = jnp.concatenate([jnp.tanh(x), obs], -1)
        assert offset == params.size
        return x, packed

    actual, layers = jax.jit(evaluate)(weights, history, goal)
    if not np.array_equal(actual, required):
        raise ValueError("instrumentation changed the policy output")
    with (out / "layers.bin").open("xb") as f:
        for layer in layers:
            np.asarray(layer).view("<u2").tofile(f)


if __name__ == "__main__":
    path = Path(sys.argv[1])
    worlds, h, seed = map(int, sys.argv[2:])
    main(path, worlds, h, seed)
    trace(path, worlds)
