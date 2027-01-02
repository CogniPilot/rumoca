"""Fast negative controls for the benchmark's acceptance criteria."""

import struct
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

import metrics
from compare import CASES, compare, pins, solve_digest, validate


class ComparisonTests(unittest.TestCase):
    def setUp(self):
        self.row = pins()
        self.data = bytes(CASES * 225 * 4)
        self.arm = {
            "linked_allocation_symbols": [],
            "object_bytes": {"flash": self.row["budget"]["text_bytes"]},
            "caller_storage": {
                "instance_including_scratch_bytes": self.row["budget"]["state_bytes"]
            },
        }
        self.host = {"outputs_sha256": self.row["parity"]["output_sha256"]}
        self.results = {"rumoca": {"arm": self.arm, "host": self.host}}

    def test_rejects_incomplete_or_nonfinite_output(self):
        with self.assertRaisesRegex(ValueError, "complete"):
            compare(self.data[:-4], self.data)
        for value in (float("nan"), float("inf")):
            with self.assertRaisesRegex(ValueError, "non-finite"):
                compare(struct.pack("<f", value) + self.data[4:], self.data)

    def test_distinguishes_signed_zero_from_numerical_error(self):
        stats = compare(struct.pack("<f", -0.0) + self.data[4:], self.data)
        self.assertEqual(stats["bit_mismatches"], 1)
        self.assertEqual(stats["max_absolute_error"], 0.0)

    def test_reports_largest_error(self):
        stats = compare(self.data[:-4] + struct.pack("<f", -0.25), self.data)
        self.assertEqual(stats["bit_mismatches"], 1)
        self.assertEqual(stats["max_absolute_error"], 0.25)

    def test_checks_both_budget_ceilings(self):
        validate(self.results, self.row)
        self.arm["object_bytes"]["flash"] += 1
        with self.assertRaisesRegex(ValueError, "flash"):
            validate(self.results, self.row)
        self.arm["object_bytes"]["flash"] -= 1
        self.arm["caller_storage"]["instance_including_scratch_bytes"] += 1
        with self.assertRaisesRegex(ValueError, "RAM"):
            validate(self.results, self.row)

    def test_rejects_wrong_parity_even_when_size_is_acceptable(self):
        for generator in ("rumoca", "loop", "casadi-mx"):
            self.results[generator] = {
                "host": {"outputs_sha256": "0" * 64},
                "arm": self.arm,
            }
            with self.assertRaisesRegex(ValueError, f"{generator} failed"):
                validate(self.results, self.row)
            self.results[generator] = {"host": self.host, "arm": self.arm}

    def test_solve_digest_requires_one_matching_header_and_unit(self):
        with TemporaryDirectory() as directory:
            unit, header = (Path(directory) / name for name in ("block.c", "block.h"))
            digest = "a" * 64
            unit.write_text(f"/* Solve program digest (BLAKE3): {digest} */")
            header.write_text(unit.read_text())
            self.assertEqual(solve_digest([unit, header]), digest)
            with self.assertRaisesRegex(ValueError, "Solve digest"):
                solve_digest([unit, unit])
            header.write_text(f"/* Solve program digest (BLAKE3): {'b' * 64} */")
            with self.assertRaisesRegex(ValueError, "Solve digest"):
                solve_digest([unit, header])

    def test_symbolic_backends_cannot_hide_a_bad_case_behind_a_larger_one(self):
        # Different magnitudes in the first two cases. Keep the second case
        # just at the limit, then exceed it by one binary32 epsilon.
        expected = bytearray(self.data)
        struct.pack_into("<f", expected, 0, 1.0)
        struct.pack_into("<f", expected, 900, 0.125)
        actual = expected.copy()
        for generator in ("casadi-sx", "symforce"):
            host = {}
            self.results[generator] = {"host": host, "arm": self.arm}
            struct.pack_into("<f", actual, 900, 0.125 * (1 + 8 * 2**-23))
            host["vs_rumoca"] = compare(actual, expected)
            validate(self.results, self.row)
            struct.pack_into("<f", actual, 900, 0.125 * (1 + 9 * 2**-23))
            host["vs_rumoca"] = compare(actual, expected)
            with self.assertRaisesRegex(ValueError, f"{generator} scaled error"):
                validate(self.results, self.row)
            del self.results[generator]

    def test_frame_scope_keeps_function_identity_and_classification(self):
        with TemporaryDirectory() as directory:
            src = Path(directory) / "example.su"
            src.write_text(
                "src.c:8:3:step\t8\tstatic\nsrc.c:9:1:other\t40\tdynamic,bounded\n"
            )
            frame = max(
                metrics.frames([src.with_suffix(".o")]), key=lambda f: f["bytes"]
            )
            self.assertEqual(frame["bytes"], 40)
            self.assertEqual(frame["function"], "src.c:9:1:other")
            self.assertEqual(frame["classification"], "dynamic,bounded")
            src.write_text("")
            with self.assertRaisesRegex(ValueError, "stack usage"):
                metrics.frames([src.with_suffix(".o")])

    def test_ram_counts_scratch_once_and_keeps_missing_bound_unknown(self):
        storage = {
            "persistent_excluding_io_bytes": 8,
            "io_bytes": 12,
            "scratch_bytes": 20,
            "instance_including_scratch_bytes": 40,
            "pointer_table_bytes": 4,
        }
        linked = {"bss": 2, "data": 6}
        self.assertEqual(
            metrics.ram_usage(storage, linked, 32)["peak_ram_bound_bytes"], 84
        )
        self.assertIsNone(
            metrics.ram_usage(storage, linked, None)["peak_ram_bound_bytes"]
        )

    def test_distribution_requires_valid_individual_observations(self):
        result = metrics.distribution(range(1, 21))
        self.assertEqual(result, {"min": 1, "median": 10.5, "p95": 19, "max": 20})
        with self.assertRaisesRegex(ValueError, "invalid host"):
            metrics.distribution([1, 0])
        with self.assertRaisesRegex(ValueError, "missing fault"):
            metrics.timings(["nan 0 225", "2 1"], 2)

    def test_rejects_linked_allocator(self):
        self.arm["linked_allocation_symbols"] = ["malloc"]
        with self.assertRaisesRegex(ValueError, "allocator"):
            validate(self.results, self.row)

    def test_conversion_helper_requires_reviewed_code_and_both_destinations(self):
        words = "ee07 0a90,eef5 7ac0,eef1 fa10,d401,f000 b809,b508,f080 4000,f000 f804,4240,eb61 0141,bd08"
        for first, second in [("b809", "f804"), ("b80b", "f806")]:
            codes = words.replace("b809", first).replace("f804", second).split(",")
            lines = [f"0:\t{code}\t" for code in codes]
            lines[4] += "b.w 8bc0 <__aeabi_f2ulz>"
            lines[7] += "bl 8bc0 <__aeabi_f2ulz>"
            listing = "<__aeabi_f2lz>:\n" + "\n".join(lines)
            self.assertEqual(metrics.helper_frame("__aeabi_f2lz", listing), 8)
            for bad in (
                listing.replace("b508", "b510"),
                listing.replace("8bc0", "8bf0", 1),
                listing.replace("f2ulz", "other", 1),
            ):
                self.assertIsNone(metrics.helper_frame("__aeabi_f2lz", bad))

    def test_uncovered_runtime_helper_is_not_free(self):
        self.assertIsNone(metrics.helper_frame("memcpy", "<memcpy>:\n 0:\t4770\tbx lr"))
        self.assertIsNone(metrics.helper_frame("other", "<other>:\n 0:\t4770\tbx lr"))
        with TemporaryDirectory() as directory:
            unit = Path(directory) / "unit.o"
            unit.with_suffix(".su").write_text("src.c:3:1:step\t8\tstatic\n")

            def output(tool, *args):
                return "  U memcpy" if tool.name.endswith("nm") else "<memcpy>:\n"

            result = metrics.stack_analysis(output, Path(directory), [unit], [])
            self.assertEqual(result["uncovered_externals"], ["memcpy"])
            self.assertIsNone(result["stack_bound_bytes"])

    def test_flash_distinguishes_rodata_and_initialized_data(self):
        sizes = metrics.sections(
            ".text 30 0\n.rodata 4 32\n.debug_info 400 0", {"text": 36, "data": 8}
        )
        self.assertEqual(
            sizes,
            {"code": 30, "rodata": 4, "other_readonly": 2, "initialized_data_image": 8},
        )

    def test_map_checks_retained_entry_and_section_sizes(self):
        listing = (
            "   0x0000 obsolete\nLinker script and memory map\n"
            ".text 0x8000 0x20\n 0x8004 step\n.rodata 0x8020 0xa\n"
        )
        parts = {"code": 32, "rodata": 10}
        metrics.check_link_map(listing, "step", parts)
        with self.assertRaisesRegex(ValueError, "missing step symbol"):
            metrics.check_link_map(listing, "obsolete", parts)
        for key in parts:
            with self.assertRaisesRegex(ValueError, "sizes disagree"):
                metrics.check_link_map(listing, "step", parts | {key: 0})
        metrics.check_link_map(
            listing.split(".rodata")[0], "step", parts | {"rodata": 0}
        )
