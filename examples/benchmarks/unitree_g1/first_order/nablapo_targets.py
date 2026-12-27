# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Record the inputs and outputs of the upstream target builder once, outside timing."""

from functools import wraps
from pathlib import Path
import sys

import jax
import numpy as np

from nablapo.cli.train import main
from nablapo.core import targets
from nablapo_regression import record_fit

factory = targets.make_update
with_fit = False


def intercept(cfg, horizon, n, cot_clip, decay_steps, action_scale, *args, **kwargs):
    if cfg.windows != 1 or cfg.step_rms != 0.03 or cfg.clip != -1 or cot_clip != 3:
        raise ValueError("expected the pinned single-window target operation")
    inputs = (cfg, horizon, n, cot_clip, decay_steps, action_scale, *args)
    update = (record_fit(directory.parent, factory, *inputs, **kwargs) if with_fit
              else factory(*inputs, **kwargs))

    def save(action, gradient, scale, target, weights):
        directory.mkdir()
        for name, array in (("action", action), ("loss_gradient", gradient), ("scale", scale),
                            ("target", target), ("weights", weights)):
            if array.dtype != np.float32:
                raise TypeError(f"unexpected {name} dtype {array.dtype}")
            np.asarray(array, dtype="<f4", order="C").tofile(directory / f"{name}.f32")

    @wraps(update)
    def traced(actor, buf, grad_a, outs, key, steps=None):
        result = update(actor, buf, grad_a, outs, key, steps)

        def first():
            fitted = result[1]
            jax.debug.callback(save, outs["a_pi"], grad_a, action_scale, fitted["tgt"][0],
                               fitted["w"][0], ordered=True)

        jax.lax.cond(buf["count"] == 0, first, lambda: None)
        return result

    return traced


if __name__ == "__main__":
    targets.make_update = intercept
    directory = Path(sys.argv[1])
    with_fit = sys.argv[2] == "fit"
    status = main(sys.argv[3:])
    jax.effects_barrier()
    sys.exit(status)
