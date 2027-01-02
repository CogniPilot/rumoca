"""Independent checks for calibration, fail-closed screening and battery outputs."""

import hashlib
import json
import math
import struct
import tomllib
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

import battery
import budgets
import workspace_evidence as workspace


def measured(flash, scratch, stack, ram):
    return {
        "arm": {
            "linked_step_bytes": {"flash": flash},
            "caller_storage": {"scratch_bytes": scratch},
            "stack_bound_bytes": stack,
            "peak_ram_bound_bytes": ram,
            "nonstack_ram_bytes": ram - stack if stack is not None else ram,
            "step_sha256": "a" * 64,
        },
        "solve_blake3": "b" * 64,
    }


class BudgetTests(unittest.TestCase):
    def test_byte_limits(self):
        for bad in ("-1", "true", "1.5"):
            with self.assertRaises(ValueError):
                budgets.parse(
                    f'objective="flash"\nram=2\nflash=4\nscratch=1\nstack={bad}'
                )
        with self.assertRaises(ValueError):
            budgets.parse('objective="host-speed"\nram=2\nflash=4\nscratch=1\nstack=0')

    def test_complete_candidate_target_keeps_root_fields(self):
        limits = budgets.parse(Path(__file__).with_name("small.toml").read_text())
        inventory = budgets.schedule(limits, {"none": measured(128, 64, 72, 200)})
        with TemporaryDirectory() as temp:
            for i, declaration in enumerate([inventory, 'inline_policy = "all"']):
                directory = Path(temp) / str(i)
                budgets.write_target(directory, declaration)
                parsed = tomllib.loads((directory / "target.toml").read_text())
                self.assertEqual(parsed["version"], 1)
                self.assertEqual(parsed["ir"], "algorithm-block")
                self.assertEqual(parsed["reads"], ["solve"])
                self.assertEqual(
                    {
                        row["id"]
                        for row in parsed["files"]
                        if row.get("structured_reference")
                    },
                    {"alg", "ac_manifest"},
                )
                if i == 0:
                    (entry,) = parsed["embedded_schedule"]["candidates"]
                    self.assertEqual(
                        set(entry),
                        {
                            "inline_policy",
                            "tile_contractions",
                            "solve_blake3",
                            "step_sha256",
                            "flash_bytes",
                            "scratch_bytes",
                            "nonstack_ram_bytes",
                            "stack_bound_bytes",
                        },
                    )
                else:
                    self.assertEqual(parsed["inline_policy"], "all")

    def test_profiles(self):
        rows = [
            measured(3224, 26896, 548, 30556),
            measured(586, 5400, 160, 8660),
            measured(3616, 10016, 152, 13304),
            measured(585212, 0, 6328, 9448),
            measured(643440, 0, 10960, 14060),
        ]
        for name, feasible in [
            ("small", [1, 2]),
            ("large", [1, 2, 3]),
            ("compact", [1]),
            ("infeasible", []),
        ]:
            limits = budgets.parse(Path(__file__).with_name(name + ".toml").read_text())
            self.assertEqual(
                [
                    i
                    for i, r in enumerate(rows)
                    if budgets.assessment(r, limits)["fits"]
                ],
                feasible,
            )

    def test_inclusive_limits_and_missing_stack(self):
        limits = {
            "flash": 128,
            "ram": 200,
            "stack": 72,
            "scratch": 64,
            "objective": "ram",
        }
        good = measured(128, 64, 72, 200)
        self.assertTrue(budgets.assessment(good, limits)["fits"])
        data = tomllib.loads(budgets.schedule(limits, {"none": good}))[
            "embedded_schedule"
        ]
        self.assertEqual(data["candidates"][0]["nonstack_ram_bytes"], 128)
        rows = tomllib.loads(budgets.schedule(limits, {"none": good, "tiled": good}))
        untiled, tiled = rows["embedded_schedule"]["candidates"]
        self.assertFalse(untiled["tile_contractions"])
        self.assertTrue(tiled["tile_contractions"])
        self.assertEqual(untiled["inline_policy"], tiled["inline_policy"])
        bad = measured(1, 1, None, 1)
        self.assertFalse(budgets.assessment(bad, limits)["fits"])
        with self.assertRaisesRegex(ValueError, "inclusive stack"):
            budgets.schedule(limits, {"none": bad})

    def test_battery_oracle_rejects_nonfinite_and_first_iteration_only(self):
        xs = battery.inputs("current")
        values = [battery.oracle("current", x) for x in xs]
        battery.check("current", struct.pack("<64f", *values))
        self.assertEqual(xs[-1], [0, 0, 0, 1])
        self.assertAlmostEqual(values[-1], 13.35)
        with self.assertRaises(ValueError):
            battery.check("current", struct.pack("<64f", *values[:-1], 0.35))
        for bad in (math.nan, 13.35):
            values[1] = bad
            with self.assertRaises(ValueError):
                battery.check("current", struct.pack("<64f", *values))

    def test_voltage_clamps(self):
        self.assertEqual(battery.oracle("voltage", [-1, -1]), 13.0)
        self.assertAlmostEqual(battery.oracle("voltage", [2, 0]), 16.8)
        self.assertEqual(battery.oracle("voltage", [0.5, 900]), 0)


class WorkspaceTests(unittest.TestCase):
    def setUp(self):
        self.body = "float rumoca_galec_p0[4];"
        self.first = {
            "program": 0,
            "register": 1,
            "first": 0,
            "last": 2,
            "pool": 0,
            "elements": 4,
            "scalar": workspace.REAL,
        }
        self.last = self.first | {"first": 3, "last": 4, "elements": 2, "program": 1}
        self.plan = {
            "root_program": 1,
            "intervals": [self.first, self.last],
            "uniform": [None, None, None, 0],
            "discard": [False],
            "handoff": [None, None, 1, None],
            "result": [None] * 4,
        }

    def test_prefix_reuse_across_programs_requires_disjoint_closed_intervals(self):
        proof = workspace.frame("fn0", self.plan, self.body)
        self.assertEqual(proof["float_pool_elements"], [4])
        for change in (
            {"first": 2},
            {"last": 2},
            {"first": True},
            {"pool": 1},
            {"program": 0},
            {"program": 2},
            {"elements": 5},
            {"scalar": {"kind": "boolean"}},
        ):
            plan = self.plan | {"intervals": [self.first, self.last | change]}
            with self.subTest(change=change), self.assertRaises(ValueError):
                workspace.frame("fn0", plan, self.body)
        with self.assertRaises(ValueError):
            workspace.frame("fn0", self.plan, self.body.replace("float", "int32_t"))

    def test_omitted_storage_cannot_conflict(self):
        for change in (
            {"handoff": [None, None, 0, None]},
            {"handoff": [None, None, 1, 1], "uniform": [None] * 4},
            {"uniform": [None, None, None, 1]},
            {"result": [0, None, None, None], "discard": [True]},
            {"result": [None, 0, None, None]},
            {"discard": [1]},
            {"uniform": []},
        ):
            with self.subTest(change=change), self.assertRaises(ValueError):
                workspace.frame("fn0", self.plan | change, self.body)

    def test_replay_requires_full_owner_set_and_fresh_sources(self):
        with TemporaryDirectory() as temp:
            directory = Path(temp)
            digest = "a" * 64
            header = f"/* Solve program digest (BLAKE3): {digest}\n */\n"
            c = ""
            for name in ["fn0", *sorted(workspace.METHODS)]:
                header += (
                    f"/* Solve workspace {name} {json.dumps(self.plan)} */\n"
                    f"struct TestRumocaGalec{name.capitalize()} {{\n{self.body}\n}};\n"
                )
                scope = "level1" if name == "fn0" else "methods"
                c += f"&scratch->{scope}.{name};\n"

            def result():
                return {
                    "sources": {
                        p.name: hashlib.sha256(p.read_bytes()).hexdigest()
                        for p in directory.iterdir()
                    },
                    "solve_blake3": digest,
                }

            source = directory / "test.c"
            source.write_text(c)
            (directory / "test.h").write_text(header)
            original = result()
            self.assertEqual(len(workspace.replay(directory, original)["owners"]), 7)
            with self.assertRaisesRegex(ValueError, "identity"):
                workspace.replay(directory, original | {"solve_blake3": "b" * 64})
            source.write_text(c.split("\n", 1)[1])
            with self.assertRaisesRegex(ValueError, "artifact"):
                workspace.replay(directory, original)
            with self.assertRaisesRegex(ValueError, "owners"):
                workspace.replay(directory, result())
