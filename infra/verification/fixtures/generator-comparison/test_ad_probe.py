"""Negative controls for nonfinite propagation and the next joint step."""

import math
import struct
import unittest

from ad.compare_ad import check_probe


def outputs(indices):
    values = [0, 0, 1, 0, 1, -1, 2, 1, 0, 10, -1, 0, 13]
    for index in indices:
        values[index] = math.nan
    return struct.pack("<13f", *values)


ZERO = struct.pack("<13f", 0, 0, 0, 0, 1, -1, 0, 0, 0, 0, 0, 0, 0)
CLOSED = [0, 1, 3, 8, 11]
TANGENT = sorted(CLOSED + [2, 4, 10, 12])


class ProbeTests(unittest.TestCase):
    def test_pinned_propagation_and_recovery(self):
        for name in ("rumoca", "analytic", "casadi-mx", "casadi-sx", "symforce"):
            indices = TANGENT if name == "rumoca" else CLOSED
            stats = {"status": 0, "nonfinite_outputs": len(indices)}
            check_probe(name, outputs(indices), ZERO, stats)
            self.assertEqual(stats["nonfinite_output_indices"], indices)
            self.assertTrue(stats["zero_recovery_bit_exact"])
            wrong = CLOSED if name == "rumoca" else TANGENT
            stats["nonfinite_outputs"] = len(wrong)
            with self.assertRaises(ValueError):
                check_probe(name, outputs(wrong), ZERO, stats)

    def test_corrupt_output_status_or_recovery_fails(self):
        probe = outputs(TANGENT)
        negative = struct.pack("<f", -0.0) + ZERO[4:]
        for data, recovery, status, count in (
            (probe[:-4], ZERO, 0, 9),
            (outputs(TANGENT[1:] + [5]), ZERO, 0, 9),
            (struct.pack("<f", math.inf) + probe[4:], ZERO, 0, 9),
            (probe[:20] + struct.pack("<f", 1) + probe[24:], ZERO, 0, 9),
            (probe, negative, 0, 9),
            (probe, ZERO, 0x80000000, 9),
            (probe, ZERO, 1, 9),
            (probe, ZERO, 0, 8),
        ):
            stats = {"status": status, "nonfinite_outputs": count}
            with self.subTest(stats=stats, data=data), self.assertRaises(ValueError):
                check_probe("rumoca", data, recovery, stats)
