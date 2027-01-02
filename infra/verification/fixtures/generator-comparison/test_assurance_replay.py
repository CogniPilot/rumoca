"""Negative controls for the ProductGraph evidence index. No generated code runs."""

import json
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

import assurance_replay as replay


class EvidenceTests(unittest.TestCase):
    def setUp(self):
        work = TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name)

    def test_missing_or_stale_model_anchors_and_dependencies(self):
        model = (replay.bench.FIXTURE / "ProductGraph.mo").read_text()
        comments = [
            f"/* Modelica trace: ProductGraph.mo:{p}-{p}. */"
            for p in ("10:3", "11:3", "23:5")
        ]
        sites = [
            {"id": "f0.d0", "inputs": [None, None]},
            {"id": "f0.d1", "inputs": [0, None]},
        ]
        code = "\n".join(comments)
        links = replay.anchors(model, code, sites)
        self.assertEqual([r["c_lines"] for r in links], [[1], [2], [3]])
        for source, text, graph in [
            (model, "\n".join(comments[:-1]), sites),
            (model.replace("P := U * V", "P := V * U"), code, sites),
            (model, code, sites[::-1]),
        ]:
            with self.assertRaises(ValueError):
                replay.anchors(source, text, graph)

    def test_missing_controls_success_or_changed_diagnostic(self):
        controls = {}
        for name, expected in replay.NEGATIVES.items():
            path = self.root / ("reject-" + name) / "compiler.log"
            path.parent.mkdir()
            path.write_text(expected)
            controls[name] = {
                "status": 1,
                "diagnostic": expected,
                "log_sha256": replay.digest(path),
            }
        replay.negative_logs(self.root, controls)
        for bad in [
            {},
            {"budget": controls["budget"]},
            controls | {"budget": controls["budget"] | {"status": 0}},
        ]:
            with self.assertRaises(ValueError):
                replay.negative_logs(self.root, bad)
        path.write_text("unrelated failure")
        with self.assertRaises(ValueError):
            replay.negative_logs(self.root, controls)

    def test_no_report_or_stale_compiler_cannot_issue_index(self):
        compiler = self.root / "rumoca"
        compiler.write_bytes(b"unexecuted")
        path = self.root / "report.json"
        path.write_text('{"passed":false,"passed":true}')
        with self.assertRaisesRegex(ValueError, "duplicate"):
            replay.index(self.root, compiler)
        path.write_text(
            json.dumps(
                {
                    "passed": True,
                    "repository_commit": "0" * 40,
                    "repository_dirty": False,
                    "sha256": {"rumoca": "0" * 64},
                }
            )
        )
        with self.assertRaisesRegex(ValueError, "compiler"):
            replay.index(self.root, compiler)
        self.assertFalse((self.root / "assurance.json").exists())

    def test_canonical_record_is_read_only_and_cannot_promote_credit(self):
        data = {"credit": "none", "results": {"G2": "/replays/host/rebuild/graph"}}
        replay.check_or_record(self.root, True, data)
        replay.check_or_record(self.root, False, data)
        with self.assertRaises(FileExistsError):
            replay.check_or_record(self.root, True, data)
        for change in [{"credit": "qualified"}, {"results": {}}]:
            with self.assertRaisesRegex(ValueError, "index"):
                replay.check_or_record(self.root, False, data | change)

    def test_wrong_selection_or_missing_oracle_or_changed_executable(self):
        observed = []
        for pair in replay.bench.PAIRS:
            directory = self.root / "-".join(pair)
            directory.mkdir()
            for file in ("test", "step.elf"):
                (directory / file).write_text(file)
            linked = {
                "choices": list(pair),
                "step_sha256": replay.digest(directory / "step.elf"),
                "flash_bytes": 16,
                "scratch_bytes": 8,
                "stack_bound_bytes": 4,
                "nonstack_ram_bytes": 12,
            }
            raw = [10 * replay.bench.BATCH] * replay.bench.SAMPLES
            observed.append(
                {
                    "linked": linked,
                    "executable_sha256": replay.digest(directory / "test"),
                    "batch_ns": raw,
                    **replay.bench.split_timings(raw),
                    "sha256": {},
                    "oracle_and_nonfinite_recovery_passed": True,
                }
            )
        graph = {
            "complete": True,
            "choices": ["portable", "portable"],
            "duration_ns": 10,
            "sites": [],
            "reference_solve_blake3": "1" * 64,
            "profile": "test factorial fit",
        }
        host = {
            "site_ns": replay.bench.fit(observed)[0],
            "limits_bytes": replay.bench.footprint(observed[0]),
            "synthetic_prices": False,
            "rebuild": observed[0] | {"graph": graph},
        }
        report = {
            "observed": observed,
            "replays": {"host": host},
            "profile": "test",
            "sites": [],
            "reference_solve_blake3": graph["reference_solve_blake3"],
        }
        replay.host_selection(self.root, report)
        for row, key, value in [
            (graph, "choices", ["scalar", "portable"]),
            (observed[1], "oracle_and_nonfinite_recovery_passed", False),
            (observed[2], "executable_sha256", "0" * 64),
        ]:
            old = row[key]
            row[key] = value
            with self.assertRaises(ValueError):
                replay.host_selection(self.root, report)
            row[key] = old
