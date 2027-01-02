"""Independent controls for timing partitions and optional emulator evidence."""

import itertools
import tomllib
import unittest
from collections import Counter
from pathlib import Path
from tempfile import TemporaryDirectory
from types import SimpleNamespace
from unittest.mock import patch

import m7_events
import product_graph as graph
import product_trials as trials


class CalibrationTests(unittest.TestCase):
    def test_reversing_validation_order_does_not_change_the_fit(self):
        def observations(sign):
            rows = []
            for index in range(len(graph.PAIRS)):
                batches = [100 + index * 2] * 16 + [200 + sign * index] * 15
                raw = [ns * graph.BATCH for ns in batches]
                rows.append({"batch_ns": raw, "linked": {}, **graph.split_timings(raw)})
            return rows

        rows = observations(-1)
        prices, _ = graph.fit(rows)
        self.assertEqual(graph.fit(rows), graph.fit(observations(1)))
        self.assertEqual(rows[0]["fit_ns"]["median"], 100)
        self.assertEqual(rows[-1]["held_out_ns"]["median"], 192)
        report = {
            "observed": rows,
            "reference_solve_blake3": "0" * 64,
            "sites": [{"id": "a"}, {"id": "b"}],
        }
        text = graph.target(report, "test", prices, {})
        linked = tomllib.loads("[product_graph]\n" + text)["product_graph"]["linked"]
        self.assertEqual(linked[-1]["observed_step_ns"], [192] * 15)

    def test_feasible_ranking_reports_misses_and_ties_without_timing_gate(self):
        feasible = graph.PAIRS[:3]
        rows = {
            pair: {"held_out_ns": {"median": median, "mad": 2}}
            for pair, median in zip(graph.PAIRS[:4], [10, 9, 9, 1], strict=True)
        }
        costs = dict(zip(graph.PAIRS[:4], [5, 6, 7, 8], strict=True))
        result = graph.ranking(rows, feasible, costs, feasible[0])
        self.assertEqual(result["selected_rank"], 3)
        self.assertEqual(result["observed_regret_ns"], 1)
        self.assertEqual(result["fastest_observed_feasible"], feasible[1])
        self.assertEqual(
            result["pair_counts"],
            {"discordant": 2, "concordant": 0, "tied_in_either": 1},
        )
        self.assertEqual(result["ranking"][0]["held_out_mad_ns"], 2)

    def test_incomplete_or_bad_batches_fail(self):
        for raw in [[1] * 30, [1] * 31 + [1], [1] * 30 + [0]]:
            with self.assertRaises(ValueError):
                graph.split_timings(raw)


class InputTrialTests(unittest.TestCase):
    def test_every_position_and_directed_adjacent_pair_occurs_twice(self):
        blocks = list(trials.orders())
        self.assertEqual(len(blocks), 18)
        for block in blocks:
            self.assertEqual(sorted(block), list(range(9)))
        for column in zip(*blocks, strict=True):
            self.assertEqual(Counter(column), Counter(list(range(9)) * 2))
        neighbors = Counter(
            (a, b) for block in blocks for a, b in itertools.pairwise(block)
        )
        self.assertEqual(len(neighbors), 72)
        self.assertEqual(set(neighbors.values()), {2})

    def test_wrong_input_or_elapsed_time_is_rejected(self):
        values = " ".join(float(v).hex() for v in trials.EXPECTED["fractional"])
        self.assertEqual(trials.parse_trial("fractional", f"123 {values}"), 123)
        with self.assertRaises(ValueError):
            trials.parse_trial("cancellation", f"123 {values}")
        for output in [f"0 {values}", f"123 {values} 0", "1 nan", ""]:
            with self.assertRaises(ValueError):
                trials.parse_trial("fractional", output)

    def test_reject_changed_probe_before_measurement(self):
        pair = graph.PAIRS[0]
        probe = {"linked": {"choices": pair}, "executable_sha256": "0" * 64}
        with TemporaryDirectory() as root:
            binary = Path(root) / "-".join(pair) / "test"
            binary.parent.mkdir()
            binary.write_text("changed")
            with self.assertRaisesRegex(ValueError, "changed trial executable"):
                trials.collect(Path(root), [pair], [probe], graph.BATCH, "training")

    def test_replay_before_holdout_and_score_both_fits_on_identical_samples(self):
        events = []

        def collect(_output, pairs, _observed, _batch, name):
            events.append(name)
            sign = -1 if name == "fractional" else 1
            return {
                "input": name,
                "rows": [
                    {
                        "choices": p,
                        "ns_per_step": {"median": 100 + sign * i * 2, "mad": 0},
                    }
                    for i, p in enumerate(pairs)
                ],
            }

        def decision(prices, choice):
            return {"site_ns": prices, "rebuild": {"graph": {"choices": choice}}}

        def replay(_args, report, name, prices, _limits):
            events.append(name)
            self.assertLess(prices[0]["portable"], prices[0]["tiled"])
            report["replays"][name] = decision(prices, graph.PAIRS[0])

        old = [{"portable": 40, "scalar": 30, "tiled": 20}] * 2
        report = {"observed": [], "replays": {"host": decision(old, graph.PAIRS[-1])}}
        with (
            patch.object(trials, "collect", collect),
            patch.object(graph, "replay", replay),
        ):
            graph.validate_inputs(SimpleNamespace(output=Path.cwd()), report, {})
        self.assertEqual(
            events, ["training", "host-balanced", "fractional", "cancellation"]
        )
        first, second = report["input_validation"]["held_out"]
        self.assertEqual(first["scores"]["host"]["selected_rank"], 1)
        self.assertEqual(first["scores"]["host-balanced"]["selected_rank"], 9)
        self.assertEqual(
            first["scores"]["host-balanced"]["pair_counts"]["discordant"], 36
        )
        self.assertAlmostEqual(
            first["scores"]["host-balanced"]["regret_percent"], 1600 / 84
        )
        self.assertEqual(second["scores"]["host-balanced"]["observed_regret_ns"], 0)
        self.assertEqual(second["scores"]["host"]["observed_regret_ns"], 16)


class EventTests(unittest.TestCase):
    def test_single_direct_call_only(self):
        call = "  e2: f000 fb75  bl 7d0 <step>\n"
        self.assertEqual(m7_events.bounds(call, "step"), (0xE2, 0x7D0))
        for text in ["", call * 2, call.replace("bl ", "blx ")]:
            with self.assertRaisesRegex(ValueError, "one direct"):
                m7_events.bounds(text, "step")

    def test_no_success_without_complete_ordered_events_within_ceiling(self):
        rows = [f"{index},10,2,3,8,12" for index in range(64)]
        text = "\n".join(rows)
        stats = m7_events.summarize(text, 10)
        self.assertEqual(stats["summary"]["write_bytes"]["max"], 12)
        with self.assertRaisesRegex(ValueError, "exceeds"):
            m7_events.summarize(text, 9)
        for broken in [
            "",
            "\n".join(rows[:-1]),
            text + "\n" + rows[0],
            text.replace("60,", "61,"),
            text.replace(",3,", ",0,"),
        ]:
            with self.assertRaises(ValueError):
                m7_events.summarize(broken, None)

    def test_unpinned_header_is_rejected_before_compiling(self):
        with TemporaryDirectory() as root:
            header = Path(root) / "qemu-plugin.h"
            header.write_text("not the pinned API")
            with self.assertRaisesRegex(ValueError, "pinned QEMU"):
                m7_events.build(header, Path(root) / "events.so", "QEMU")


if __name__ == "__main__":
    unittest.main()
