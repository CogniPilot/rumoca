# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

import unittest
from types import SimpleNamespace

import numpy as np
import torch

from teacher_evaluation import command_profile, score


class FrozenTeacherTest(unittest.TestCase):
    def test_straight_walk_survives_command_resampling_and_restores_sampler(self):
        commands = {k: torch.ones((2, n)) for k, n in (("twist", 3), ("head_pose", 4), ("body_pose", 6))}
        term = SimpleNamespace(is_standing_env=torch.ones(2, dtype=torch.bool))
        draws = []

        def sample(dt):
            draws.append(dt)
            for tensor in commands.values():
                tensor.fill_(1.)
            term.is_standing_env.fill_(True)

        manager = SimpleNamespace(compute=sample, get_command=commands.get, get_term=lambda _: term)
        with command_profile(manager, True):
            for dt in (0., .02):
                manager.compute(dt=dt)
                torch.testing.assert_close(commands["twist"], torch.tensor([[.25, 0., 0.]] * 2))
                self.assertFalse(term.is_standing_env.any())
                self.assertFalse(commands["head_pose"].any() or commands["body_pose"].any())
        self.assertIs(manager.compute, sample)
        with command_profile(manager, False):
            manager.compute(dt=.02)
            self.assertTrue(commands["twist"].eq(1.).all())
        self.assertEqual(draws, [0., .02, .02])

    def test_transfer_requires_opposite_support_and_excludes_resets(self):
        feet = np.array([[1, 0], [1, 1], [0, 1], [0, 0], [1, 0]], dtype=bool)
        feet = np.repeat(feet[:, None, :], 2, axis=1)
        done = np.zeros((5, 2), dtype=bool)
        done[2, 1] = True
        command = np.zeros((5, 2, 3))
        command[:, :, 1] = -0.25
        velocity = command.copy()
        velocity[2:, 1] = 80.0
        result = score(command, velocity, feet, done, 0.02)
        self.assertEqual(result["survivors"], 1)
        self.assertEqual(result["valid_samples"], 7)
        self.assertEqual(result["survivors_with_two_transfers"], 1)
        self.assertEqual(result["median_support_transfers"], 1)
        self.assertEqual(result["xy_rmse_m_s"], 0)
        self.assertEqual(result["along_command_m_s"], 0.25)
        with self.assertRaises(ValueError):
            score(command, velocity, feet, ~done, 0.02)

    def test_standing_does_not_count_as_walking(self):
        still = np.zeros((5, 3, 3))
        feet = np.ones((5, 3, 2), dtype=bool)
        done = np.zeros((5, 3), dtype=bool)
        result = score(still, still, feet, done, 0.02)
        self.assertEqual(result["survivors"], 3)
        self.assertEqual(result["survivors_with_two_transfers"], 0)
        self.assertIsNone(result["along_command_m_s"])
        still[1, 0, 0] = np.nan
        with self.assertRaises(ValueError):
            score(still, still, feet, done, 0.02)
