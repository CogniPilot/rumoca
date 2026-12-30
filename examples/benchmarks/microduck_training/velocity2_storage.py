"""Isolate derived reset fields before MJLab captures the Velocity2 graphs."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

from contextlib import contextmanager
from unittest.mock import patch

# MuJoCo Warp 3.8.1 _src/io.py set_const_0 writes these fields for each
# world. _compute_actuator_acc0 indexes worldid directly. Several other
# kernels wrap the index, which aliases randomized worlds on a shared row.
RESET_FIELDS = (
    "actuator_acc0",
    "cam_pos0", "cam_poscom0", "cam_mat0",
    "light_pos0", "light_poscom0", "light_dir0",
)
STORAGE = "per-world-reset-v1"


def missing(model, names, worlds):
    result = []
    for name in names:
        count = getattr(model, name).shape[0]
        if count == worlds:
            continue
        if count != 1:
            raise ValueError(f"Unexpected leading dimension for {name}: {count} in {worlds} worlds")
        result.append(name)
    return tuple(result)


@contextmanager
def reset_storage():
    """Extend the original field list before startup, with one graph recapture."""
    from mjlab.sim.randomization import expand_model_fields
    from mjlab.sim.sim import Simulation

    original = Simulation.expand_model_fields

    def expand(sim, fields):
        from warp import ScopedDevice

        model, worlds = sim.wp_model, sim.num_envs
        extra = missing(model, RESET_FIELDS, worlds)
        stats = missing(model.stat, ("meaninertia",), worlds)
        if stats:
            with ScopedDevice(sim.wp_device):
                expand_model_fields(model.stat, worlds, list(stats))
        original(sim, tuple(dict.fromkeys((*fields, *extra))))
        if missing(model, RESET_FIELDS, worlds) or missing(model.stat, ("meaninertia",), worlds):
            raise RuntimeError("Velocity2 requires independent reset storage for each world")

    with patch.object(Simulation, "expand_model_fields", expand):
        yield
