"""Exercise reset and state ownership without allocating a GPU graph."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

from types import SimpleNamespace
import unittest

import torch
import warp as wp

from physics_batches import PhysicsBatches


class Simulation:
    step_graph = None
    wp_model = SimpleNamespace(na=0, nmocap=0)

    def __init__(self):
        data = SimpleNamespace(nworld=2)
        for name in (*PhysicsBatches.outputs, "ctrl"):
            dims = (2, 1) if name in ("ctrl", "qpos", "qacc_warmstart") else (2,)
            dtype = torch.int32 if name == "overflow" else torch.float32
            setattr(data, name, wp.from_torch(torch.zeros(dims, dtype=dtype)))
        self.wp_data = data

    def step(self):
        warm = wp.to_torch(self.wp_data.qacc_warmstart)
        warm.add_(wp.to_torch(self.wp_data.ctrl))
        wp.to_torch(self.wp_data.qpos).add_(warm)
        wp.to_torch(self.wp_data.time).add_(1)
        wp.to_torch(self.wp_data.overflow).add_(1)

    def reset(self, indices):
        for key in PhysicsBatches.inputs:
            wp.to_torch(getattr(self.wp_data, key))[indices] = 0


class PhysicsBatchTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        wp.init()

    def test_reset_crosses_groups_and_leaves_other_worlds_untouched(self):
        sim = PhysicsBatches(Simulation(), 6)
        data = sim.wp_data
        wp.to_torch(data.ctrl)[:, 0] = torch.arange(1, 7)
        sim.step()
        sim.reset(torch.tensor([1, 4]))
        sim.step()
        self.assertEqual(wp.to_torch(data.qpos).flatten().tolist(), [3, 0, 9, 12, 0, 18])
        self.assertEqual(wp.to_torch(data.qacc_warmstart).flatten().tolist(), [2, 0, 6, 8, 0, 12])
        self.assertEqual(wp.to_torch(data.time).tolist(), [2, 1, 2, 2, 1, 2])
        self.assertEqual(wp.to_torch(data.overflow).tolist(), [2, 1, 2, 2, 1, 2])

    def test_rejects_incomplete_groups_and_untracked_states(self):
        with self.assertRaises(ValueError):
            PhysicsBatches(Simulation(), 3)
        for field in ("na", "nmocap"):
            sim = Simulation()
            sim.wp_model = SimpleNamespace(na=0, nmocap=0)
            setattr(sim.wp_model, field, 1)
            with self.assertRaises(ValueError):
                PhysicsBatches(sim, 6)


if __name__ == "__main__":
    unittest.main()
