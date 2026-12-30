# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Compare the same carry task derivatives on independent plant deployments."""

from contextlib import nullcontext
import json
from pathlib import Path
import sys

import numpy as np
from nablapo.core.trainer import jax_setup
from nablapo.tasks.hoi.task import HoiTask

import agibot
import controls

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from task_reference import record_task


def assess(task, ordered, stock):
    # Use exactly the matmul precision selected by the upstream trainer and evaluator.
    # A bare JAX process can round the transpose matmuls to TF32.
    jax_setup()
    probe = json.loads((ordered / "probe.json").read_text())
    cfg = agibot.resolve("nablapo:demos/hoi_box.toml").config.task
    if stock:
        _, identity = controls.g1_source(cfg, task)
        if any(probe[k] != v for k, v in identity.items()):
            raise ValueError("changed G1 probe identity")
    with nullcontext() if stock else agibot.bindings(task, probe["model"], cfg, probe):
        env = HoiTask(cfg).make_env()
        env.attach_physics()
        agibot.check_features(task, env)
        active = 9 if stock else 6
        np.testing.assert_array_equal(env.w_pair, [1] * active + [0] * (11 - active))
        inputs, raw = controls.perturbed(env, with_action=True)
        held = np.fromfile(ordered / "input.bin", "<f4").reshape(2624, 238)
        np.testing.assert_array_equal(np.concatenate(inputs, axis=1), held[:, :154])
        record_task(env, ordered, raw)


if __name__ == "__main__":
    assess(Path(sys.argv[1]), Path(sys.argv[2]), sys.argv[3:] == ["--g1"])
