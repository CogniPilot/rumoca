"""A failed validation or process alone cannot establish a known discrepancy."""

import io
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest.mock import patch

import check_efmi_beta2 as check


class CandidateEvidenceTests(unittest.TestCase):
    def test_rejects_changed_schema_tree_and_checker(self):
        with tempfile.TemporaryDirectory() as tmp, io.BytesIO() as data:
            root = Path(tmp)
            with zipfile.ZipFile(data, "w") as package:
                package.writestr("schemas/" + check.XSD[check.AC], b"drift")
            with self.assertRaisesRegex(ValueError, "schema tree drift"):
                check.unpack(data.getvalue(), root)
            with self.assertRaisesRegex(ValueError, "checker source drift"):
                check.compatibility(root, b"", {}, root)

    @patch("check_efmi_beta2.subprocess.run")
    def test_cardinality_rejection_is_exact(self, run):
        known = (
            "AlgorithmCode/manifest.xml:15: element Function: Schemas validity error : "
            "Element 'Function': This element is not expected.\n"
            "AlgorithmCode/manifest.xml fails to validate\n"
        )
        run.return_value = subprocess.CompletedProcess([], 3, "", known)
        self.assertFalse(check.validate(".", check.AC, True)["validated"])
        for status, message in [
            (0, ""),
            (1, known),
            (3, known + "other error\n"),
            (3, known.replace(":15:", ":17:")),
            (3, known.replace("Function", "Clock")),
        ]:
            run.return_value = subprocess.CompletedProcess([], status, "", message)
            with self.subTest(message=message), self.assertRaises(ValueError):
                check.validate(".", check.AC, True)
        run.return_value = subprocess.CompletedProcess([], 3, "", known)
        for name in check.XSD:
            with self.assertRaises(ValueError):
                check.validate(".", name)

    def test_legacy_outcomes_are_not_interchangeable(self):
        result = subprocess.CompletedProcess(
            [],
            1,
            "Checking if the given file exists and is an eFMU archive\n"
            "The given file has not '.fmu' as file extension\n",
            "",
        )
        direct, renamed, prefixed = check.TRANSCRIPTS
        self.assertEqual(
            check.verify_transcript(direct, result, "/tmp/checker")["exit"], 1
        )
        for mode in (renamed, prefixed):
            with self.assertRaises(ValueError):
                check.verify_transcript(mode, result, "/tmp/checker")
        for status, out, err in [
            (0, result.stdout, ""),
            (1, result.stdout, "warning"),
            (1, result.stdout + "other error", ""),
            (1, "", ""),
        ]:
            diagnostic = subprocess.CompletedProcess([], status, out, err)
            with self.assertRaises(ValueError):
                check.verify_transcript(direct, diagnostic, "/tmp/checker")
