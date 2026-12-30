# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Check sparse factor and solve reduction witnesses with CPU arrays only."""

import unittest

import numpy as np

from backlash_atomic import Pattern, _advance, _metrics, audit, factor, solve


class AtomicOrderTest(unittest.TestCase):
    def setUp(self):
        # Root and 33 leaves. The first 32 updates subtract 2^-26 each.
        # They round away at 1 but are representable after subtracting 7/8 squared.
        self.pattern = Pattern([-1] + [0] * 33)
        self.mass = np.array([1] + [1, 2**-13] * 32 + [1, 7/8], dtype=np.float32)
        self.force = np.array([1] + [2**-13] * 32 + [7/8], dtype=np.float32)

    def system(self, factor_reverse, solve_reverse):
        # Explicit closed form for this star, independent of the replay routines.
        def pivot(reverse):
            return np.float32(1 - (7/8)**2 - (32 * 2**-26 if reverse else 0))

        d = pivot(factor_reverse)
        lower = np.array([d] + [2**-13, 1] * 32 + [7/8, 1], dtype=np.float32)
        inverse = np.ones(34, dtype=np.float32)
        inverse[0] /= d
        x = self.force.copy()
        x[0] = pivot(solve_reverse) * inverse[0]
        x[1:] -= x[0] * self.force[1:]
        return self.mass, lower, inverse, self.force, x

    def test_replay_is_bit_exact_for_both_orders_independently(self):
        for factor_reverse in (False, True):
            for solve_reverse in (False, True):
                with self.subTest(factor_reverse=factor_reverse, solve_reverse=solve_reverse):
                    system = self.system(factor_reverse, solve_reverse)
                    choices, reverse = audit(self.pattern, 0, system)
                    self.assertEqual(choices[0], factor_reverse)
                    self.assertEqual(reverse, solve_reverse)
                    lower, inverse = factor(self.pattern, self.mass, 0, choices)
                    x = solve(self.pattern, lower, inverse, self.force, reverse)
                    np.testing.assert_array_equal(x.view(np.uint32), system[-1].view(np.uint32))

    def test_factor_and_solve_have_different_launch_domains(self):
        for world in range(32):
            groups = self.pattern.groups(world)[0]
            self.assertEqual([len(g) for g in groups], [32 - world, 1 + world])
            self.assertEqual([k for group in groups for k, _ in group], list(range(1, 34)))
        # The same 33 contributions span different lane sets when packed
        # after a preceding world. The solve always starts on lane zero.
        with self.assertRaisesRegex(ValueError, "column"):
            audit(self.pattern, 1, self.system(True, False))

    def test_noncontiguous_siblings_can_cross_a_warp_between_writes(self):
        # In world 1 the level starts on lane 31. The next warp starts
        # with a write to parent 2, and its lane 1 returns to parent 1.
        pattern = Pattern([-1, 0, 0] + [1, 2] * 15 + [1])
        first, second = pattern.groups(1)[1:3]
        self.assertEqual([len(group) for group in first], [1, 15])
        self.assertEqual([len(group) for group in second], [15])
        self.assertEqual(first[0][0][0], 3)
        self.assertEqual(first[1][0][0], 5)

    def test_implicit_velocity_rounds_once(self):
        step = np.float32(1 - 2**-23)
        accel = np.array([1 + 2**-23], dtype=np.float32)
        rate = np.array([-1], dtype=np.float32)
        target = np.array([-2**-46], dtype=np.float32)
        self.assertEqual(_metrics(_advance(rate, accel, step), target)["unequal_bits"], 0)
        self.assertEqual(_metrics(rate + step * accel, target)["unequal_bits"], 1)

    def test_rejects_unreachable_bits(self):
        for array, cell in ((1, 0), (1, 13), (2, 0), (4, 3)):
            with self.subTest(array=array, cell=cell), self.assertRaises(ValueError):
                system = self.system(False, False)
                system[array].view(np.uint32)[cell] ^= np.uint32(1)
                audit(self.pattern, 0, system)

    def test_rejects_bad_tree_or_precision(self):
        for parents in ([], [1], [-1, -1], [-1, 1], [-1] + [0] * 34):
            with self.subTest(parents=parents), self.assertRaises(ValueError):
                Pattern(parents)
        with self.assertRaises(ValueError):
            system = self.system(False, False)
            audit(self.pattern, 0, (self.mass.astype(np.float64), *system[1:]))
        with self.assertRaises(ValueError):
            system = self.system(False, False)
            system[1][0] = np.nan
            audit(self.pattern, 0, system)


if __name__ == "__main__":
    unittest.main()
