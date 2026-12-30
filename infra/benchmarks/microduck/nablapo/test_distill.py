# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""CPU-only contract tests. Run with the Pollen interpreter."""

import unittest
from unittest.mock import patch

import numpy as np
import torch

import distill as d


class TransferTest(unittest.TestCase):
    def test_joint_target_preserves_offsets_until_saturation(self):
        neutral = d.HOME + .00004
        a = np.linspace(-1., 1., d.MOTORS, dtype=np.float32)
        raw = d.target(a, neutral)
        target = neutral + .5 * np.tanh(raw)
        self.assertTrue(np.isfinite(raw).all())
        self.assertAlmostEqual(float(raw[-1]), d.BOUND, places=6)
        self.assertAlmostEqual(float(raw[0]), -d.BOUND, places=6)
        np.testing.assert_allclose(target[4:10], (d.HOME + a)[4:10], atol=1e-7)

    def test_every_learner_feature_has_its_teacher_scale(self):
        values = torch.arange(61, dtype=torch.float32)[None, :]
        mean, var = d.normalize({"obs_normalizer._mean": values, "obs_normalizer._std": values + 1})
        source = torch.cat((values[0, 48:51], values[0, :48]))
        units = torch.tensor([1.] * 23 + [.05] * 14 + [2.] * 14)
        torch.testing.assert_close(mean, source * units)
        torch.testing.assert_close(var.sqrt(), (source + 1.01) * units)
        self.assertTrue((var > 0).all())

    def test_velocity_lag_teacher_history_and_fall(self):
        inputs = []
        q0 = np.zeros(d.Q, np.float32)
        q0[7:] = d.HOME

        def teach(_, context):
            inputs.append(context.copy())
            return np.full((d.WORLDS, d.MOTORS), .2, np.float32)

        def walk(mode, x):
            y = np.zeros((d.WORLDS, d.OUT_WORDS), np.float32)
            y[:, :d.Q] = q0
            if mode == 1:
                y[:, d.STATE] = x[:, d.COMMAND]
            if mode == 2:
                y[:, 27:41] = len(inputs)
                y[:, d.STATE + d.OBS + 1] = len(inputs) == 3
            return y

        with patch.object(d, "teacher", teach), self.assertRaisesRegex(ValueError, "incomplete"):
            d.demonstrate(walk, None, q0)
        self.assertEqual(len(inputs), 3)
        np.testing.assert_array_equal(inputs[0][:, 20:48], 0.)
        np.testing.assert_array_equal(inputs[1][:, 20:34], 0.)
        np.testing.assert_array_equal(inputs[2][:, 20:34], 1.)
        np.testing.assert_array_equal(inputs[1][:, 34:48], np.float32(.2))
        np.testing.assert_array_equal(inputs[1][:, 48], .25)
        np.testing.assert_array_equal(inputs[1][:, 49:], 0.)


if __name__ == "__main__":
    unittest.main()
