# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""CPU-only checks in the locked reference interpreter."""

from hashlib import sha256
from pathlib import Path
from tempfile import TemporaryDirectory
from types import SimpleNamespace
import unittest

import numpy as np

from check_controls import field
import controls


class ControlTest(unittest.TestCase):
    def setUp(self):
        self.env = SimpleNamespace(
            ref_qpos=np.zeros((657, 43), dtype="<f4"),
            ref_qvel=np.zeros((657, 41), dtype="<f4"),
            ctrl_lo=np.linspace(-2, -.1, 29, dtype="<f4"),
            ctrl_hi=np.linspace(.1, 2, 29, dtype="<f4"),
            action_scale=np.ones(29, dtype="<f4"),
        )

    def test_every_hinge_and_endpoint(self):
        q, v, w, u = controls.bounds(self.env)
        for x in (q, v, w):
            np.testing.assert_array_equal(x[::2], x[1::2])
        np.testing.assert_array_equal(np.count_nonzero(u[::2] != u[1::2], axis=1), 1)
        for i, (lo, hi) in enumerate(zip(self.env.ctrl_lo, self.env.ctrl_hi, strict=True)):
            rows = slice(4*i, 4*i+4)
            expected = [lo, np.nextafter(lo, np.float32(-np.inf)), hi, np.nextafter(hi, np.float32(np.inf))]
            np.testing.assert_array_equal(u[rows, i], expected)
            np.testing.assert_array_equal(q[rows, i+7], [lo, lo, hi, hi])
        np.testing.assert_array_equal(self.env.ref_qpos, 0)
        np.testing.assert_array_equal(controls.perturbed(self.env)[3][::4], 0)

    def test_task_replay_uses_the_original_unclipped_policy_residuals(self):
        inputs, raw = controls.perturbed(self.env, with_action=True)
        expected = controls.perturbed(self.env)
        for got, want in zip(inputs, expected, strict=True):
            np.testing.assert_array_equal(got, want)
        target = inputs[3]
        np.testing.assert_array_equal(target, np.clip(raw, self.env.ctrl_lo, self.env.ctrl_hi))
        self.assertGreater(np.count_nonzero(raw != target), 0)
        np.testing.assert_array_equal(raw[::4], 0)

    def test_capture_rejects_byte_and_shape_drift(self):
        with TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = root / "pairs.bin"
            valid = np.ones((536, 4), dtype="<f4")
            valid.tofile(source)
            manifest = {"pairs": sha256(valid.tobytes()).hexdigest()}
            np.testing.assert_array_equal(field(root, "pairs", manifest), valid)
            source.write_bytes(bytes(valid.nbytes))
            with self.assertRaises(ValueError):
                field(root, "pairs", manifest)
            for bad in (valid[1:], np.full_like(valid, np.nan)):
                bad.tofile(source)
                with self.assertRaises(ValueError):
                    field(root, "pairs", {"pairs": sha256(bad.tobytes()).hexdigest()})

    def test_reject_bad_derivative_and_state(self):
        for t in (1, 4):
            step = np.zeros((2624, 238 + 4*t), dtype="<f4")
            step[::2, -29:] = 1
            expected = {"pairs": 1312, "state_changes": 0}
            self.assertEqual(controls.check_bounds(step, t, True), expected)
            for row, col in [(44, -18), (55, -16), (4, 124)]:
                bad = step.copy()
                bad[row, col] = 1 - bad[row, col]
                with self.assertRaises(ValueError):
                    controls.check_bounds(bad, t, True)


if __name__ == "__main__":
    unittest.main()
