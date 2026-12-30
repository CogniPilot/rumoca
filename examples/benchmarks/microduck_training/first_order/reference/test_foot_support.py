# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Run with the pinned evaluator's interpreter. No training or GPU required."""

import unittest

import mujoco as mj
import numpy as np

from foot_support import GAP_M, measure, support


class FootSupport(unittest.TestCase):
    def test_stance_and_flight_are_not_single_support(self):
        gaps = np.array([[-.001, 0.], [GAP_M, 0.], [.003, .005]])
        result = support(gaps)
        self.assertEqual(result["single_support_decisions"], 0)
        self.assertEqual(result["support_switches"], 0)
        self.assertEqual(result["peak_clearance_m"], .005)

    def test_only_a_change_of_support_side_counts(self):
        gaps = np.array([[0., .007], [0., .005], [0., 0.], [.006, 0.],
                         [0., 0.], [.005, 0.], [0., .004]])
        result = support(gaps)
        self.assertEqual(result["single_support_decisions"], 5)
        self.assertEqual(result["support_switches"], 2)

    def test_no_pose_before_first_step_fall(self):
        self.assertEqual(support(np.empty((0, 2)))["peak_clearance_m"], 0.)
        with self.assertRaises(ValueError):
            support(np.array([[np.nan, 0.]]))

    def test_lowest_sphere_per_foot_relative_to_floor(self):
        # Interleave the pairs. A raised toe with the heel down must still count as stance.
        feet = "".join(
            f'<body pos="{x} 0 .11"><joint type="slide" axis="0 0 1"/>'
            + "".join(f'<geom name="{s}{i}" size=".01" pos="0 0 {i*.01}"/>' for i in range(4))
            + '</body>' for s, x in (("l", -.1), ("r", .1)))
        pairs = "".join(f'<pair geom1="floor" geom2="{s}{i}"/>' for i in range(4) for s in "lr")
        model = mj.MjModel.from_xml_string(
            '<mujoco><worldbody><geom name="floor" type="plane" size="1 1 .01" pos="0 0 .1"/>'
            f'{feet}</worldbody><contact>{pairs}</contact></mujoco>')
        ids = list(range(model.npair))
        poses = np.array([[0., 0.], [.006, 0.], [0., .008]])
        result = measure(model, ids, poses)
        self.assertAlmostEqual(result["peak_clearance_m"], .008)
        self.assertEqual(result["single_support_decisions"], 2)
        self.assertEqual(result["support_switches"], 1)
        with self.assertRaises(ValueError):
            measure(model, ids[:-1], poses)


if __name__ == "__main__":
    unittest.main()
