"""Conservative frame accounting for a single, section-GC linked step."""

import unittest
from pathlib import Path
from unittest.mock import patch

import metrics

DROP = " .text.setup\n                0x00000000       0x20 arm0.o\n"
MAP = (
    "Discarded input sections\n"
    + DROP
    + "Memory Configuration\nLinker script and memory map\n"
    + " .text.step 0x8000 0x40 arm0.o\n .text.part.isra.0 0x8040 0x18 arm0.o\n"
)
TABLE = (
    "00000000 g     F .text.setup\t00000020 setup\n"
    "00000000 g     F .text.step\t00000040 step\n"
    "00000000 l     F .text.part.isra.0\t00000018 part.isra.0\n"
)
LIVE = ["step", "part.isra.0", "memset"]


def frame(name, size):
    return {
        "function": "unit.c:1:5:" + name,
        "object": "arm0.o",
        "bytes": size,
        "classification": "static",
    }


RECORDS = [frame("step", 32), frame("part.isra", 8), frame("setup", 24)]


class LinkedStackTests(unittest.TestCase):
    def test_includes_static_caller_local_clone_and_reviewed_import(self):
        stack = {
            "stack_bound_bytes": 76,
            "reviewed_helper_frames_bytes": {"memset": 12},
            "bound_basis": "all frames",
        }

        def run(tool, flag, unit):
            self.assertEqual(
                (tool.name, flag, unit), ("arm-none-eabi-objdump", "-t", "arm0.o")
            )
            return TABLE

        def replay():
            return metrics.linked_step_stack(run, Path("bin"), ["arm0.o"], LIVE, stack)

        with patch.object(metrics, "frames", return_value=RECORDS):
            with patch.object(Path, "read_text", return_value=MAP):
                result = replay()
            with patch.object(Path, "read_text", return_value="unknown map"):
                fallback = replay()
            stack["stack_bound_bytes"] = 75
            with self.assertRaisesRegex(ValueError, "inconsistent compiler"):
                replay()
            stack["stack_bound_bytes"] = None
            self.assertIsNone(replay()["stack_bound_bytes"])
        self.assertEqual(fallback["stack_bound_bytes"], 76)
        self.assertEqual(result["all_compiled_stack_bound_bytes"], 76)
        self.assertEqual(result["linked_stack_bound_bytes"], 32 + 8 + 12)
        self.assertEqual(result["stack_bound_bytes"], 52)
        self.assertEqual(
            result["discarded_compiler_frames"],
            [RECORDS[2] | {"section": ".text.setup", "section_bytes": 32}],
        )

    def test_ambiguous_or_missing_evidence_never_reduces_bound(self):
        def excluded(rows=RECORDS, listing=MAP, symbols=LIVE, table=TABLE):
            return metrics.discarded_frames(rows, listing, symbols, {"arm0.o": table})

        for listing in [
            MAP.replace(DROP, ""),
            MAP.replace(DROP, DROP + DROP),
            MAP.replace("0x20", "0x21"),
            MAP.replace("arm0.o", "other.o"),
            MAP.replace("Memory Configuration", ""),
            MAP + " .text.setup 0x9000 0x20 arm0.o\n",
        ]:
            with self.subTest(listing=listing):
                self.assertEqual(excluded(listing=listing), [])
        for symbols in [[], LIVE + ["setup"], LIVE + ["setup.isra.0"]]:
            self.assertEqual(excluded(symbols=symbols), [])
        for table in [
            "",
            TABLE + TABLE,
            TABLE.replace("g     F", "l     F"),
            TABLE.replace(".text.setup", ".text.other"),
            TABLE.replace("00000020", "00000024"),
        ]:
            self.assertEqual(excluded(table=table), [])
        for rows in [
            RECORDS + [frame("setup", 8)],
            RECORDS + [frame("setup.isra", 4)],
            [frame("setup", 24) | {"object": "other.o"}],
            [frame("setup", 24) | {"function": "unit.cc:1:1:setup"}],
        ]:
            self.assertEqual(excluded(rows=rows), [])
