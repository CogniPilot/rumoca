# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Storage checks for Velocity2 reset randomization."""

import unittest
from types import SimpleNamespace

from velocity2_storage import RESET_FIELDS, missing


class ResetStorageTest(unittest.TestCase):
    def test_only_broadcast_fields_need_storage(self):
        model = SimpleNamespace(**{key: SimpleNamespace(shape=(1, 1)) for key in RESET_FIELDS})
        model.actuator_acc0.shape = (1, 14)
        self.assertFalse(missing(model, RESET_FIELDS, 1))
        self.assertEqual(missing(model, RESET_FIELDS, 4), RESET_FIELDS)
        model.actuator_acc0.shape = (4, 14)
        self.assertEqual(missing(model, RESET_FIELDS, 4), RESET_FIELDS[1:])

    def test_invalid_world_count_fails_before_expansion(self):
        stat = SimpleNamespace(meaninertia=SimpleNamespace(shape=(2,)))
        with self.assertRaisesRegex(ValueError, "meaninertia"):
            missing(stat, ("meaninertia",), 4)
