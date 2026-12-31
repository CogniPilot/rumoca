# SPDX-License-Identifier: Apache-2.0
"""Run with python3 -m unittest discover -s examples/benchmarks/solvers."""

import unittest
from unittest.mock import patch
from pathlib import Path
from types import SimpleNamespace
import json
import subprocess

from compare_steps import matched, measure, methods, run_sweep, summary, work_precision


def sample(name, tolerance, error, micros, problem="stiff"):
    return {
        "problem": problem, "method": name, "rtol": tolerance,
        "max_error": error, "best_us": micros, "steps": 3,
    }


class ComparisonTests(unittest.TestCase):
    def test_julia_reference_uses_the_pinned_project_and_script(self):
        args = SimpleNamespace(runtime=Path("runtime"), diffsol=Path("diffsol"), julia="julia")
        command, = [cmd for cmd, *_ in methods(args, "stiff", Path("step")) if cmd[0] == "julia"]
        project = Path(next(arg.split("=", 1)[1] for arg in command if arg.startswith("--project=")))
        self.assertTrue((project / "Project.toml").is_file())
        self.assertTrue(Path(command[-2]).samefile(Path(__file__).with_name("tsit5_upstream.jl")))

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

    def test_a_slow_round_cannot_dominate_the_ratio_or_hide_a_missed_error_bound(self):
        rows = []
        for i, (time, error) in enumerate([(2, 1e-6), (3, 1e-6), (60, 2e-6)], 1):
            rows.append(sample("BDF", 1e-6, error, time) | {"round": i})
            rows.append(sample("Diffsol bdf", 1e-6, 1e-6, 6) | {"round": i})
        comparisons = list(matched(rows, rounds=3))
        self.assertEqual(comparisons[0]["speedup"], 2)
        self.assertEqual(comparisons[0]["max_error"], 2e-6)
        missing, measured = work_precision(rows, [1e-6, 2e-6], rounds=3)
        self.assertIsNone(missing["speedup"])
        self.assertEqual(measured["rumoca_run"]["median_best_us"], 3)
        self.assertEqual(measured["speedup"], 2)
        report = summary([missing, measured])
        self.assertEqual(report["BDF"], {"faster": 1, "comparable": 1, "median_speedup": 2})
        self.assertIsNone(report["NDF"]["median_speedup"])

    @patch("compare_steps.subprocess.run")
    def test_heat_equation_requires_the_requested_state_count(self, run):
        row = sample("diffsol bdf", 1e-6, 0.0, 1, problem="heat-8")
        row.update(repeats=1, best_seconds=1e-6, worst_seconds=2e-6)
        for width in (2, 8, 9):
            run.return_value = subprocess.CompletedProcess([], 0, json.dumps(row | {"x": [0.] * width}))
            result, failure = measure([], "heat-8", "Diffsol bdf", "diffsol bdf", "1e-6", 1)
            self.assertEqual(result is not None, width == 8)
            self.assertEqual(failure is not None, width != 8)

    @patch("compare_steps.measure")
    def test_scaling_comparison_alternates_only_the_two_bdf_runners(self, measure):
        args = SimpleNamespace(runtime=Path("runtime"), diffsol=Path("diffsol"), julia=None,
                               tolerances=["1e-6"], repeats=1, rounds=2, bdf_sizes=[8, 32])
        measure.return_value = ({}, None)
        results, failures = run_sweep(args)
        self.assertFalse(failures)
        self.assertEqual(len(results), 8)
        self.assertEqual([(call.args[1], call.args[2]) for call in measure.call_args_list], [
            (problem, method) for problem in ("heat-8", "heat-32")
            for method in ("Rumoca runtime BDF", "Diffsol bdf", "Diffsol bdf", "Rumoca runtime BDF")
        ])

    @patch("compare_steps.measure")
    @patch("compare_steps.methods")
    def test_rounds_reverse_the_order_and_never_compare_an_incomplete_configuration(self, methods, measure):
        methods.side_effect = lambda *_: [([], name, 1, 60) for name in ["NDF", "Diffsol bdf"]]
        args = SimpleNamespace(stiff=None, oscillator=None, tolerances=["1e-6"],
                               repeats=1, rounds=2, bdf_sizes=[])
        calls = []

        def run(_, problem, name, *unused):
            calls.append(name)
            if len(calls) == 3:
                return None, {"problem": problem, "diagnostic": "timed out"}
            return sample(name, 1e-6, 1e-6, 5, problem), None

        measure.side_effect = run
        results, failures = run_sweep(args)
        self.assertEqual(calls, ["NDF", "Diffsol bdf", "Diffsol bdf", "NDF"] * 2)
        self.assertEqual(failures, [{"problem": "stiff", "diagnostic": "timed out", "round": 2}])
        self.assertEqual([p["problem"] for p in matched(results, rounds=2)], ["oscillator"])
        self.assertIsNone(next(work_precision(results, [1e-6], rounds=2))["speedup"])
