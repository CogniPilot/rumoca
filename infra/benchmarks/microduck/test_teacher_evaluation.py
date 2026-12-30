# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

import unittest

import numpy as np

from teacher_evaluation import score


class FrozenTeacherTest(unittest.TestCase):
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
