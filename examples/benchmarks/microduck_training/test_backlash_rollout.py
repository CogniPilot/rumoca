# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""A replay can read inputs, but no intermediate reference state or solved row."""

from pathlib import Path
from tempfile import TemporaryDirectory
import unittest

import numpy as np

from backlash_bindings import ADVANCED, Bindings, MODEL, TRAINING_STAGES
from backlash_probe import contiguous_inputs
from backlash_drift import check_inputs, check_models, require_equal


class RolloutTest(unittest.TestCase):
    def test_repeat_checks_layout_and_signed_zero(self):
        value = np.array([0.0], np.float32)
        for changed in (-value, value.reshape(1, 1), value.astype(np.float64)):
            with self.assertRaisesRegex(ValueError, "input mismatch"):
                require_equal(value, changed, "state")

    def test_repeat_rejects_missing_or_changed_model(self):
        with TemporaryDirectory() as first, TemporaryDirectory() as second:
            a, b = Path(first), Path(second)
            for folder in (a, b):
                for name in MODEL:
                    np.save(folder / f"m_{name}.npy", np.zeros(2, np.float32))
            self.assertEqual(check_models(a, b), len(set(MODEL)))
            np.save(b / "m_body_mass.npy", np.ones(2, np.float32))
            with self.assertRaisesRegex(ValueError, "body_mass"):
                check_models(a, b)
            (b / "m_body_mass.npy").unlink()
            with self.assertRaisesRegex(ValueError, "missing model"):
                check_models(a, b)

    def test_repeat_checks_inputs_but_allows_state_drift(self):
        with TemporaryDirectory() as first, TemporaryDirectory() as second:
            a, b = Path(first), Path(second)
            for i, folder in enumerate((a, b)):
                for key in ADVANCED:
                    np.save(folder / f"d0_{key}.npy", np.zeros(2, np.float32))
                    for prefix in ("after0", "d1"):
                        np.save(folder / f"{prefix}_{key}.npy", np.full(2, i, np.float32))
                for tick in range(2):
                    for key in ("ctrl", "qfrc_applied", "xfrc_applied"):
                        np.save(folder / f"d{tick}_{key}.npy", np.ones(2, np.float32))
            check_inputs(a, b, 2)
            np.save(b / "d1_ctrl.npy", np.zeros(2, np.float32))
            with self.assertRaisesRegex(ValueError, "tick 1 ctrl"):
                check_inputs(a, b, 2)

    def test_reject_state_injection(self):
        with TemporaryDirectory() as folder:
            path = Path(folder)
            control = ("ctrl", "qfrc_applied", "xfrc_applied")
            for key in (*control, *ADVANCED):
                np.save(path / f"d1_{key}.npy", np.zeros(2, np.float32))
            for key in ADVANCED:
                np.save(path / f"after0_{key}.npy", np.zeros(2, np.float32))
            self.assertEqual(set(contiguous_inputs(path, 1)), set(control))
            for key in ADVANCED:
                np.save(path / f"after0_{key}.npy", np.ones(2, np.float32))
                with self.subTest(key=key), self.assertRaisesRegex(ValueError, "Nonconsecutive"):
                    contiguous_inputs(path, 1)
                np.save(path / f"after0_{key}.npy", np.zeros(2, np.float32))

    def test_live_graph_requires_every_module(self):
        class FakeBindings(Bindings):
            def as_dict(self):
                return {}

        with TemporaryDirectory() as folder:
            path = Path(folder)
            for name in TRAINING_STAGES:
                (path / name).mkdir()
                (path / name / f"{name}.cubin").touch()
            batch = FakeBindings({}, {})
            config = batch.request(path)
            self.assertEqual(config["inertia"], config["integration"]["inertia"])
            for name in TRAINING_STAGES:
                binary = path / name / f"{name}.cubin"
                binary.unlink()
                with self.subTest(name=name), self.assertRaises(FileNotFoundError):
                    batch.request(path)
                binary.touch()
