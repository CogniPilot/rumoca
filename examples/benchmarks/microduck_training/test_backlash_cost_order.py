# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Hand-computed examples of the Newton cost issue order."""

import unittest

import numpy as np

from backlash_cost_order import _broadcast, _check_substitution, _groups, _possible, emission_order


class PanelSolveTest(unittest.TestCase):
    def test_prior_panel_dot_and_last_two_rows(self):
        lower = np.eye(34, dtype=np.float32)
        lower[np.triu_indices(34, 1)] = np.nan  # Poison all unused entries.
        rhs = np.zeros(34, dtype=np.float32)
        # Prior tile dot rounds (2^24 + 1) - 2^24 to zero. Subtracting
        # the terms directly from rhs[16] would change the result.
        rhs[:3] = [2**24, 1, -(2**24)]
        lower[16, :3] = 1
        rhs[16] = 1
        lower[32, 16] = 2
        lower[33, 32] = 4
        y = _broadcast(lower, rhs, False)
        self.assertEqual((y[16], y[32], y[33]), (1, -2, 8))
        x = _broadcast(lower, y, True)
        self.assertEqual((x[33], x[32], x[16]), (8, -34, 69))

    def test_reciprocal_rounds_before_multiplication(self):
        lower = np.eye(34, dtype=np.float32)
        lower[32, 32] = 7
        rhs = np.zeros(34, dtype=np.float32)
        rhs[32] = 3
        actual = _broadcast(lower, rhs, False)[32]
        self.assertEqual(actual, np.float32(3) * np.float32(1 / 7))
        self.assertNotEqual(actual, np.float32(3 / 7))

    def test_panel_subtract_product_is_fused(self):
        lower = np.eye(34, dtype=np.float32)
        lower[33, 32] = 1 + 2**-23
        rhs = np.zeros(34, dtype=np.float32)
        rhs[32:] = [1 - 2**-23, 1]
        # 1 - (1 + e)(1 - e) gives e^2. Rounding the product first gives zero.
        self.assertEqual(_broadcast(lower, rhs, False)[33], np.float32(2**-46))

    def test_recorded_signed_zero_is_checked(self):
        lower = np.eye(34, dtype=np.float32)[None, None]
        rhs = np.zeros((1, 1, 34), dtype=np.float32)
        rhs[0, 0, 0] = -0.0
        record = dict(lower=lower, gradient=rhs, solved=rhs.copy(), iters=[0])
        self.assertEqual(_check_substitution(record, 0), 34)
        record["solved"][0, 0, 0] = 0.0
        with self.assertRaisesRegex(ValueError, "axis=0"):
            _check_substitution(record, 0)


class CostDeliveryTest(unittest.TestCase):
    def test_ties_take_fall_through(self):
        # Equal outer split. Two negative dry lanes, one quadratic,
        # one positive. All three conditional branches tie.
        states = np.array([2, 2, 1, 3, 0, 0, 1, 1])
        self.assertEqual(emission_order(4, states), [0, 1, 2, 3])
        # The extra satisfied row participates in the vote, then exits.
        self.assertEqual(emission_order(4, np.append(states, 0)), [1, 2, 3, 0])

    def test_each_path_with_the_smaller_mask_goes_first(self):
        states = np.array([2, 1, 1, 1, 3, 0, 1])
        self.assertEqual(emission_order(5, states), [0, 3, 2, 1])

    def test_issue_order_can_flip_the_stop_bit(self):
        # Groups contribute 2^24 and [1, 1]. Adding the large term first
        # loses each 1 individually, while the reverse keeps both.
        states = np.array([1, 1, 1, 0, 0])
        raw = np.array([1, 1, -4096, 1, 1], np.float32)
        weight = np.full(5, 2, np.float32)
        loss = np.array([3, 3, 0, 0, 0], np.float32)

        def costs(world, fixed=False):
            groups = _groups(world, 2, states, raw, weight, loss, fixed)
            return _possible(groups, np.float32(0))

        self.assertEqual(costs(0, fixed=True), {2**24})
        self.assertEqual(costs(0), {2**24 + 2})
        previous = 2**24 + 2
        self.assertFalse(previous - max(costs(0, fixed=True)) < 1e-6)
        self.assertTrue(previous - max(costs(0)) < 1e-6)
        # World one starts at lane 28. In it all contributing rows remain
        # together. At world eight the lane is zero again.
        self.assertEqual(costs(1), {2**24})
        self.assertEqual(costs(8), costs(0))

    def test_warps_interleave_but_lane_order_is_fixed(self):
        s = np.float32(1)
        big = np.float32(2**24)
        groups = [[[big]], [[s, s]]]
        self.assertEqual(_possible(groups, np.float32(0)), {2**24, 2**24 + 2})
        self.assertEqual(_possible([[[big, s, s]]], np.float32(0)), {2**24})


if __name__ == "__main__":
    unittest.main()
