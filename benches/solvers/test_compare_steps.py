# SPDX-License-Identifier: Apache-2.0
"""Run with python3 -m unittest discover -s benches/solvers."""

import unittest
from unittest.mock import patch
import json
import subprocess

from compare_steps import matched, measure, work_precision


def sample(name, tolerance, error, micros, problem="stiff"):
    return {
        "problem": problem, "method": name, "rtol": tolerance,
        "max_error": error, "best_us": micros, "steps": 3,
    }


class ComparisonTests(unittest.TestCase):
    def test_all_bdf_variants_use_the_matching_reference(self):
        rows = [sample(name, 1e-6, 1e-6, 5) for name in ("BDF", "NDF", "Rumoca runtime BDF")]
        rows.extend([
            sample("Diffsol bdf", 1e-6, 2e-6, 15),
            sample("Diffsol bdf", 1e-6, 1e-6, 1, problem="oscillator"),
            sample("Diffsol bdf", 1e-5, 1e-5, 4),
        ])
        pairs = list(matched(rows))
        self.assertEqual(len(pairs), 3)
        self.assertTrue(all(pair["speedup"] == 3 for pair in pairs))

    def test_accuracy_budget_compares_only_successful_measured_runs(self):
        rows = [
            sample("Tsitouras", 1e-4, 1e-4, 1),
            sample("Tsitouras", 1e-6, 8e-7, 4),
            sample("Tsitouras", 1e-8, 1e-8, 8),
            sample("Diffsol tsit45", 1e-6, 2e-6, 2),
            sample("Diffsol tsit45", 1e-8, 2e-8, 5),
        ]
        comparable, missing = work_precision(rows, [1e-6, 1e-8])
        self.assertEqual(comparable["rumoca_run"]["rtol"], 1e-6)
        self.assertEqual(comparable["reference_run"]["rtol"], 1e-8)
        self.assertEqual(comparable["speedup"], 5 / 4)
        self.assertIsNone(missing["reference_run"])
        self.assertIsNone(missing["speedup"])

    @patch("compare_steps.subprocess.run")
    def test_invalid_reference_output_is_a_failure(self, run):
        row = sample("diffsol bdf", 1e-6, 0.0, 1)
        row.update(x=[0.0, 0.0], repeats=1, best_seconds=1e-6, worst_seconds=2e-6)
        for change in ({"method": "diffsol tsit45"}, {"problem": "oscillator"},
                       {"max_error": float("nan")}, {"steps": 0}, {"best_seconds": -1}):
            with self.subTest(change=change):
                run.return_value = subprocess.CompletedProcess([], 0, json.dumps(row | change))
                result, failure = measure(["ref"], "stiff", "Diffsol bdf", "diffsol bdf", "1e-6", 1)
                self.assertIsNone(result)
                self.assertTrue(failure["diagnostic"])
