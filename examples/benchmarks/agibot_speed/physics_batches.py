"""Run independent groups of SONIC 089 worlds during an untimed Warp capture."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

from types import SimpleNamespace

import warp as wp

from policy_capture import PhysicsCapture


class PhysicsBatches:
    """Reuse a small MJLab graph while keeping one full-width policy and optimizer.

    The fixture has no actuator activation state, applied forces, or moving
    mocap bodies. Each group owns its warm start and sticky overflow flags.
    Solver scratch and contact records are recomputed by every graph launch.
    """

    inputs = (*PhysicsCapture.state, "ctrl", "overflow")
    outputs = (*PhysicsCapture.state, *PhysicsCapture.diagnostics, *PhysicsCapture.stages)

    def __init__(self, simulation, worlds):
        self.simulation = simulation
        self.wp_model = simulation.wp_model
        self.step_graph = simulation.step_graph
        data = simulation.wp_data
        self.width = data.nworld
        if self.wp_model.na or self.wp_model.nmocap or worlds % self.width:
            raise ValueError("Expected whole groups of stateless SONIC 089 actuators")
        fields = (*self.outputs, "ctrl")
        self.group = {key: wp.to_torch(getattr(data, key)) for key in fields}
        self.full = {key: view.repeat(worlds // self.width, *([1] * (view.ndim - 1)))
                     for key, view in self.group.items()}
        self.wp_data = SimpleNamespace(nworld=worlds, **{
            name: wp.from_torch(tensor) for name, tensor in self.full.items()
        })
        self.groups = [slice(start, start + self.width) for start in range(0, worlds, self.width)]

    def _load(self, rows):
        for name in self.inputs:
            self.group[name].copy_(self.full[name][rows])

    def _store(self, rows, fields):
        for name in fields:
            self.full[name][rows].copy_(self.group[name])

    def step(self):
        for rows in self.groups:
            self._load(rows)
            self.simulation.step()
            self._store(rows, self.outputs)

    def reset(self, indices):
        for rows in self.groups:
            local = indices[(indices >= rows.start) & (indices < rows.stop)] - rows.start
            if local.numel():
                self._load(rows)
                self.simulation.reset(local)
                self._store(rows, self.inputs)
