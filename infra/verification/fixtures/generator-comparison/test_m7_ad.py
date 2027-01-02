"""Offline controls for replay admission and the 65-call plugin protocol."""

import math
import struct
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory
from unittest.mock import patch

import compare
import m7_ad
import m7_events
from ad import compare_ad, oracle


class ReplayTests(unittest.TestCase):
    @patch("m7_ad.subprocess.check_output", return_value="Arm GNU 15.2.Rel1")
    def test_complete_matching_report_and_inputs_required(self, _compiler):
        with TemporaryDirectory() as new:
            root = Path(new)
            data = root / "inputs.bin"
            data.write_bytes(oracle.stream())
            names = ["rumoca", "analytic"]
            report = {
                "passed": True,
                "requested": names,
                "results": dict.fromkeys(names),
                "excluded_by_smoke": compare_ad.OPTIONAL,
                "unmeasured": [],
                "cases": oracle.CASES,
                "arm_target": "arm-none-eabi",
                "arm_options": compare.ARM,
                "common_options": compare.COMMON,
                "cxx_options": compare.CXX,
                "input_sha256": compare.digest(data),
                "compilers": ["gcc", "g++", "Arm GNU 15.2.Rel1"],
                "sha256": {
                    p.name: compare.digest(p)
                    for p in compare_ad.HERE.glob("*.*")
                    if p.is_file()
                },
            }
            self.assertEqual(m7_ad.validate(report, root, "gcc"), names)
            for change in [
                {"passed": False},
                {"excluded_by_smoke": []},
                {"unmeasured": ["analytic"]},
                {"arm_options": []},
                {"results": {"rumoca": {}}},
                {"sha256": {"MatchedAD.mo": "old"}},
            ]:
                with self.subTest(change=change), self.assertRaises(ValueError):
                    m7_ad.validate(report | change, root, "gcc")
            data.write_bytes(data.read_bytes()[32:])
            report["input_sha256"] = compare.digest(data)
            with self.assertRaises(ValueError):
                m7_ad.validate(report, root, "gcc")

    def test_ad_stream_must_match_oracle_probe_and_report(self):
        outputs = b"".join(
            struct.pack("<13f", *oracle.reference(row)) for row in oracle.inputs()
        )
        probe = struct.pack(
            "<13f",
            math.nan,
            math.nan,
            1,
            math.nan,
            1,
            -1,
            2,
            1,
            math.nan,
            10,
            -1,
            math.nan,
            13,
        )
        host = {
            "nan_probe": {
                "status": None,
                "nonfinite_outputs": 5,
                "nonfinite_output_indices": [0, 1, 3, 8, 11],
                "zero_recovery_bit_exact": True,
            },
            "max_absolute_errors": oracle.check(outputs),
        }
        m7_ad.check_host("analytic", host, outputs, probe)
        for change, data, fault in [
            ({}, outputs[:-4], probe),
            ({}, outputs, probe[:-4]),
            ({"max_absolute_errors": {}}, outputs, probe),
            ({"nan_probe": host["nan_probe"] | {"status": 1}}, outputs, probe),
            (
                {"nan_probe": host["nan_probe"] | {"zero_recovery_bit_exact": False}},
                outputs,
                probe,
            ),
        ]:
            with self.assertRaises(ValueError):
                m7_ad.check_host("analytic", host | change, data, fault)

    def test_probe_events_are_separate_and_every_call_is_required(self):
        rows = ["0,120,4,5,16,20"] + [f"{index + 1},90,3,2,12,8" for index in range(64)]
        events = m7_events.summarize("\n".join(rows), None, probe=True)
        self.assertEqual(events["nan_probe"]["dispatches"], 120)
        self.assertEqual(events["summary"]["dispatches"]["max"], 90)
        self.assertEqual(len(events["per_case"]["read_bytes"]), 64)
        for broken in [rows[:-1], rows[1:], [*rows, rows[-1]]]:
            with self.assertRaises(ValueError):
                m7_events.summarize("\n".join(broken), None, probe=True)
