# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Check contact permutation, map ranges and queue overflow without a GPU."""

import unittest

import numpy as np
import torch

from backlash_broadphase import CAPACITY, GEOMS, TERRAIN, canonical
from backlash_heightfield import MAPS, SAMPLES, validate
from backlash_profile import replicated
from backlash_witnesses import actual_contacts, ordered


class ContactQueueTest(unittest.TestCase):
    def setUp(self):
        self.pairs = np.array([[1, 3, 1803, -1, -1], [0, 2, 1803, -1, -1],
                               [1, 2, 1849, -1, -1]], dtype=np.int32)

    def test_replicas_change_only_the_world_index(self):
        pairs = canonical(self.pairs, 2)
        actual = replicated(pairs, 2, 3)
        np.testing.assert_array_equal(actual[:, 0], [0, 1, 1, 2, 3, 3, 4, 5, 5])
        np.testing.assert_array_equal(actual[:, 1:], np.tile(pairs[:, 1:], (3, 1)))
        self.assertEqual(replicated(pairs[:0], 2, 3).shape, (0, 5))
        with self.assertRaises(ValueError):
            replicated(pairs, 2, 0)

    def test_canonical_keeps_pair_metadata(self):
        self.pairs[1, 3] = 100
        np.testing.assert_array_equal(canonical(self.pairs, 2), self.pairs[[1, 2, 0]])
        self.pairs[2, :3] = self.pairs[1, :3]
        with self.assertRaisesRegex(ValueError, "Repeated"):
            canonical(self.pairs, 2)

    def test_invalid_pair_indices_and_size(self):
        for i, bad in ((0, 2), (1, -1), (1, 1803), (2, TERRAIN-1), (2, GEOMS)):
            row = self.pairs.copy()
            row[0, i] = bad
            with self.subTest(i=i, bad=bad), self.assertRaises(ValueError):
                canonical(row, 2)
        with self.assertRaisesRegex(ValueError, "overflow"):
            canonical(np.tile(self.pairs, (CAPACITY, 1)), 2)

    def test_match_by_pair_and_point_index(self):
        hit = torch.zeros((3, 14), dtype=torch.float32)
        hit[:, 0] = torch.tensor([-0.1, -0.3, -0.2])
        hit[:, 4] = torch.tensor([3, 0, 1])
        data = dict(geom_xpos=torch.empty(2, 1), nacon=torch.tensor(3),
                    ncollision=torch.tensor(3), collision_worldid=torch.from_numpy(self.pairs[:, 0]),
                    collision_pair=torch.from_numpy(self.pairs[:, 1:3]),
                    candidate_index=torch.tensor([2, 1, 2], dtype=torch.int32), contact=hit)
        keys, vals = actual_contacts(data)
        np.testing.assert_array_equal(keys, [[0, 2, 1803, 0], [1, 2, 1849, 1], [1, 2, 1849, 3]])
        np.testing.assert_array_equal(vals[:, 0], hit[[1, 2, 0], 0].numpy())
        for value in (0.25, -1, 1, 4):
            hit[0, 4] = value
            with self.subTest(value=value), self.assertRaises(ValueError):
                actual_contacts(data)
        hit[0, 4] = 3
        for value in (-1, 3):
            data["candidate_index"][1] = value
            with self.assertRaisesRegex(ValueError, "source"):
                actual_contacts(data)

    def test_empty_queue(self):
        keys, vals = ordered(np.empty((0, 4), dtype=np.int32), np.empty((0, 13), dtype=np.float32), 2)
        self.assertEqual((keys.shape, vals.shape), ((0, 4), (0, 13)))


class HeightMapsTest(unittest.TestCase):
    def test_row_layout_and_bounds(self):
        types = torch.full((GEOMS,), 6, dtype=torch.int32)
        types[:MAPS] = 1
        ids = torch.arange(GEOMS, dtype=torch.int32)[None, :]
        dims = torch.full((MAPS,), SAMPLES, dtype=torch.int32)
        offsets = torch.arange(MAPS, dtype=torch.int32)*SAMPLES**2
        sizes = torch.ones((MAPS, 4))
        values = torch.zeros((MAPS*SAMPLES**2,))

        def fields():
            return validate(types, ids, sizes, dims, dims, offsets, values)

        self.assertEqual(fields()["hfield_mapping"].tolist(), list(range(MAPS)) + [-1]*(TERRAIN-MAPS))
        for tensor, index, bad in ((ids, (0, 1), 0), (ids, (0, 0), -1), (dims, 1, 79),
                                   (offsets, 2, 1), (values, 4, float("nan")), (sizes, (5, 1), 0)):
            saved = tensor[index].clone()
            tensor[index] = bad
            with self.subTest(index=index, bad=bad), self.assertRaises(ValueError):
                fields()
            tensor[index] = saved
