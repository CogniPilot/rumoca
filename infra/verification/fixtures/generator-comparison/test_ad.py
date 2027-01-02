"""Negative controls for the joint primal and derivative comparison."""

import math
import struct
import unittest

from ad import compare_ad, oracle


class DerivativeTests(unittest.TestCase):
    def test_every_output_is_checked(self):
        data = bytearray().join(
            struct.pack("<13f", *oracle.reference(row)) for row in oracle.inputs()
        )
        self.assertEqual(oracle.check(data).keys(), oracle.FIELDS.keys())
        for component in range(13):
            for value in [7.0, math.nan]:
                mutated = data.copy()
                struct.pack_into("<f", mutated, 4 * component, value)
                with (
                    self.subTest(component=component, value=value),
                    self.assertRaises(ValueError),
                ):
                    oracle.check(mutated)
        with self.assertRaises(ValueError):
            oracle.check(data[:-4])

    def test_all_resource_limits_are_inclusive(self):
        def check(sizes):
            flash, scratch, stack, peak = sizes
            return compare_ad.margins(
                name,
                {
                    "linked_step_bytes": {"flash": flash},
                    "caller_storage": {"scratch_bytes": scratch},
                    "stack_bound_bytes": stack,
                    "peak_ram_bound_bytes": peak,
                },
            )

        for name, limits in compare_ad.LIMITS.items():
            self.assertEqual(check(limits), dict.fromkeys(compare_ad.AXES, 0))
            for axis, limit in enumerate(limits):
                for bad in (limit + 1, None, -1):
                    values = list(limits)
                    values[axis] = bad
                    with (
                        self.subTest(generator=name, axis=axis, bad=bad),
                        self.assertRaises(ValueError),
                    ):
                        check(values)
