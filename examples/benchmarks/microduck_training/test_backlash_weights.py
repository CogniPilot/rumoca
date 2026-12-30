# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

import unittest
from types import SimpleNamespace
import numpy as np
import torch

from backlash_weights import OUTPUTS, allocate, compare_weights, validate_fixture
from velocity2_storage import STORAGE


class ProjectionTest(unittest.TestCase):
    def test_no_alias_of_simulator_owned_model_storage(self):
        shapes = [(8, 34), (8, 17, 2), (8, 14)]
        model = {name: torch.ones(shape) for name, shape in zip(OUTPUTS.values(), shapes, strict=True)}
        bindings = SimpleNamespace(model=model, data={})
        allocate(bindings)
        for name, target in OUTPUTS.items():
            out = bindings.data[name]
            self.assertEqual(out.shape, model[target].shape)
            out.zero_()
            self.assertTrue((model[target] == 1).all())

    def test_one_large_inertia_cannot_hide_a_bad_world(self):
        reference = np.array([[1e6, 10.0], [1.0, 1.0]], np.float32)
        measured = reference.copy()
        measured[1, 1] += np.float32(.01)
        result = compare_weights(measured, reference)
        self.assertLess(result["relative_l2"], 1e-6)
        self.assertGreater(result["max_world_l2"], 1e-3)
        self.assertEqual(result["unequal_bits"], 1)
        with self.assertRaisesRegex(ValueError, "per randomized world"):
            compare_weights(measured[:1], reference)

    def test_requires_independent_worlds(self):
        for info in [dict(worlds=4), dict(worlds=1, reset_storage=STORAGE)]:
            with self.assertRaisesRegex(ValueError, "independently randomized"):
                validate_fixture(info)
        validate_fixture(dict(worlds=2, reset_storage=STORAGE))
