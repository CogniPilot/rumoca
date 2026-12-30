# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""CPU checks for the Velocity2 learner comparison."""

import hashlib
import json
import math
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest

from teacher_report import TASK, compare, compare_frozen, compare_policies


def write_tensor(root, name, shape, value=0):
    path = root / f"{name}.bin"
    path.parent.mkdir(parents=True, exist_ok=True)
    data = bytes([value]) * (4 * math.prod(shape))
    path.write_bytes(data)
    return dict(dtype="<f4", shape=shape, sha256=hashlib.sha256(data).hexdigest())


def fixture(run, learner, delay):
    initial = run / "initial"
    fields = {"actor/000/std_param": write_tensor(initial, "actor/000/std_param", [14])}
    for net, dims in (("actor", [61, 512, 256, 128, 14]), ("critic", [76, 512, 256, 128, 1])):
        fields[net] = write_tensor(initial, net, [4, dims[0]])
        for i, (n, m) in enumerate(zip(dims, dims[1:])):
            for key, shape in ((f"{net}/000/w{i}", [m, n]), (f"{net}/000/b{i}", [m])):
                fields[key] = write_tensor(initial, key, shape)
    (initial / "layout.json").write_text(json.dumps(dict(worlds=4, seed=42, fields=fields)))
    spec = dict(task=TASK, physics="mujoco-warp", learner=learner, worlds=4, seed=42, updates=3,
                reset_storage="per-world-reset-v1",
                packages={"mujoco-warp": "3.8.1", "rsl-rl-lib": "5.0.1"}, iterations=10000,
                record_worlds=0, capture=False)
    (run / "run.json").write_text(json.dumps(spec))
    with (run / "metrics.jsonl").open("w") as metrics:
        for i in (1, 2, 3):
            row = dict(update=i, steps=96*i, terminations=2, elapsed=7 + (i-1)*(2+delay),
                       learning_seconds=3 if i == 1 else delay, collection_seconds=2,
                       mean_reward=0.13, value=1, surrogate=-1, learning_rate=1e-4, entropy=1)
            print(json.dumps(row), file=metrics)


class TeacherReportTest(unittest.TestCase):
    def setUp(self):
        root = TemporaryDirectory()
        self.addCleanup(root.cleanup)
        self.native, self.stock = Path(root.name) / "native", Path(root.name) / "stock"
        fixture(self.native, "rumoca-cuda", 1)
        fixture(self.stock, "rsl-rl", 2)

    def test_old_pairs_with_shared_reset_storage_are_invalid(self):
        for run in (self.native, self.stock):
            path = run / "run.json"
            spec = json.loads(path.read_text())
            del spec["reset_storage"]
            path.write_text(json.dumps(spec))
        with self.assertRaisesRegex(ValueError, "per-world reset"):
            compare(self.native, self.stock)

    def test_warm_boundary(self):
        result = compare(self.native, self.stock)
        self.assertEqual(result["transitions"], 288)
        self.assertAlmostEqual(result["throughput_ratio"], 15 / 13)
        self.assertEqual(result["reported_warm_learner_ratio"], 2)
        self.assertEqual(result["rumoca"]["warm_steps_per_second"], 32)

    def test_paired_device_samples_are_separate_from_the_training_clock(self):
        sample = ("unix_ms\tused_mib\tother_compute_processes\tother_compute_mib\n"
                  "500\t80\t1\t25\n20300\t90\t0\t0\n")
        (self.native/"gpu.tsv").write_text(sample)
        with self.assertRaisesRegex(ValueError, "one trainer"):
            compare(self.native, self.stock)
        path = self.stock/"gpu.tsv"
        path.write_text(sample)
        with self.assertRaisesRegex(ValueError, "overlap"):
            compare(self.native, self.stock)
        later = sample.replace("500\t", "20500\t").replace("20300\t", "40300\t")
        path.write_text(later)
        result = compare(self.native, self.stock)
        self.assertEqual(result["training_order"], "native-first")
        stock = result["rsl_rl"]
        self.assertEqual(stock["seconds"], 15)
        self.assertEqual(stock["device_samples"]["interval_s"], 19.8)
        self.assertEqual(stock["device_samples"]["peak"]["used_mib"], 90)
        self.assertEqual(stock["device_samples"]["peak"]["other_compute_mib"], 25)
        (self.native/"gpu.tsv").write_text(later)
        path.write_text(sample)
        self.assertEqual(compare(self.native, self.stock)["training_order"], "stock-first")
        path.write_text(sample+"400\t80\t0\t0\n")
        with self.assertRaisesRegex(ValueError, "interval"):
            compare(self.native, self.stock)

    def trained_policies(self):
        scores = []
        for train in (self.native, self.stock):
            weights = train.name.encode()
            (train / "model_2.pt").write_bytes(weights)
            score = train / "score"
            scores.append(score)
            score.mkdir()
            spec = json.loads((train / "run.json").read_text())
            spec.update(learner="frozen-rsl-rl", updates=0, reset_seed=43, evaluation_steps=100)
            (score / "run.json").write_text(json.dumps(spec))
            record = dict(initial_sha256=dict(actor_obs="A", action=train.name, command="C"),
                          iteration=2, checkpoint_sha256=hashlib.sha256(weights).hexdigest(),
                          seconds=2.0, worlds=4, survivors=3, survivors_with_two_transfers=2,
                          valid_samples=328, moving_samples=175)
            (score / "evaluation.json").write_text(json.dumps(record))
        return scores

    def test_held_out_policies_bound_to_training_runs(self):
        scores = self.trained_policies()
        score = scores[-1]
        spec = json.loads((score / "run.json").read_text())
        record = json.loads((score / "evaluation.json").read_text())
        result = compare_policies(self.native, self.stock, *scores)
        self.assertEqual(result["held_out"]["rumoca"]["survivors"], 3)
        with self.assertRaisesRegex(ValueError, "final checkpoint"):
            compare_policies(self.native, self.stock, *reversed(scores))
        for key in ("actor_obs", "command"):
            initial = {**record["initial_sha256"], key: "changed"}
            (score / "evaluation.json").write_text(json.dumps(dict(record, initial_sha256=initial)))
            with self.assertRaisesRegex(ValueError, key):
                compare_policies(self.native, self.stock, *scores)
        (score / "run.json").write_text(json.dumps(dict(spec, physics="rumoca-cuda")))
        with self.assertRaisesRegex(ValueError, "held-out Warp"):
            compare_policies(self.native, self.stock, *scores)

    def test_evaluation_curriculum_matches_across_policies(self):
        scores = self.trained_policies()
        for i, directory in enumerate(scores):
            settings = directory / "run.json"
            result = directory / "evaluation.json"
            settings.write_text(json.dumps(dict(json.loads(settings.read_text()), curriculum_step=0)))
            if i == 0:
                with self.assertRaisesRegex(ValueError, "held-out Warp"):
                    compare_policies(self.native, self.stock, *scores)
            record = dict(json.loads(result.read_text()), checkpoint_step=72, curriculum_step=0)
            result.write_text(json.dumps(record))
        pair = compare_policies(self.native, self.stock, *scores)
        self.assertEqual(pair["held_out"]["protocol"]["curriculum_step"], 0)
        for key in ("checkpoint_step", "curriculum_step"):
            result.write_text(json.dumps({**record, key: 1}))
            with self.subTest(key=key), self.assertRaisesRegex(ValueError, "curriculum step"):
                compare_policies(self.native, self.stock, *scores)

    def test_straight_check_requires_matching_commands_for_both_policies(self):
        scores = self.trained_policies()
        name = "forward-0.25-neutral-v1"
        for i, score in enumerate(scores):
            spec = json.loads((score / "run.json").read_text())
            (score / "run.json").write_text(json.dumps(dict(spec, command_profile=name)))
            if i == 0:
                with self.assertRaisesRegex(ValueError, "held-out Warp"):
                    compare_policies(self.native, self.stock, *scores)
            record = json.loads((score / "evaluation.json").read_text())
            record.update(commanded_m_s=.25, moving_samples=record["valid_samples"])
            (score / "evaluation.json").write_text(json.dumps(record))
        report = compare_policies(self.native, self.stock, *scores)
        self.assertEqual(report["held_out"]["protocol"]["command_profile"], name)
        record["moving_samples"] -= 1
        (score / "evaluation.json").write_text(json.dumps(record))
        with self.assertRaisesRegex(ValueError, "uninterrupted"):
            compare_policies(self.native, self.stock, *scores)

    def test_frozen_rejects_mismatched_policy_or_initial_conditions(self):
        spec = dict(task=TASK, learner="frozen-rsl-rl", seed=42, reset_seed=43, worlds=4,
                    reset_storage="per-world-reset-v1",
                    updates=0, evaluation_steps=100)
        record = dict(initial_sha256=dict(actor_obs="A", action="B", command="C"),
                      iteration=3750, checkpoint_sha256="D", seconds=2.0, worlds=4,
                      survivors=3, survivors_with_two_transfers=2, valid_samples=328,
                      moving_samples=175)
        for folder, plant in ((self.native, "rumoca-cuda"), (self.stock, "mujoco-warp")):
            (folder / "run.json").write_text(json.dumps(dict(spec, physics=plant)))
            (folder / "evaluation.json").write_text(json.dumps(record))
        self.assertEqual(compare_frozen(self.native, self.stock)["warp"]["survivors"], 3)
        for folder, plant in ((self.native, "rumoca-cuda"), (self.stock, "mujoco-warp")):
            straight = dict(spec, physics=plant, command_profile="forward-0.25-neutral-v1")
            (folder / "run.json").write_text(json.dumps(straight))
        with self.assertRaisesRegex(ValueError, "0.25 m/s"):
            compare_frozen(self.native, self.stock)
        record.update(commanded_m_s=.25, moving_samples=328)
        for folder in (self.native, self.stock):
            (folder / "evaluation.json").write_text(json.dumps(record))
        self.assertEqual(compare_frozen(self.native, self.stock)["command_profile"], "forward-0.25-neutral-v1")
        for key in ("initial_sha256", "checkpoint_sha256", "iteration"):
            (self.native / "evaluation.json").write_text(json.dumps({**record, key: None}))
            with self.assertRaisesRegex(ValueError, "Frozen policy mismatch"):
                compare_frozen(self.native, self.stock)

    def test_native_plant_requires_all_ticks_and_refreshes(self):
        spec_file = self.native / "run.json"
        spec = json.loads(spec_file.read_text())
        spec_file.write_text(json.dumps({**spec, "physics": "rumoca-cuda"}))
        path = self.native / "metrics.jsonl"
        rows = [dict(json.loads(line), ticks=96*i, refreshes=24*i, peak_rows=80)
                for i, line in enumerate(path.read_text().splitlines(), 1)]
        def save():
            path.write_text("".join(json.dumps(row)+"\n" for row in rows))

        save()
        result = compare(self.native, self.stock)
        self.assertIn("Rumoca physics", result["scope"])
        self.assertEqual(result["stock_physics"], "mujoco-warp")
        spec_file.write_text(json.dumps({**spec, "physics": "rumoca-cuda", "reset_weights": True}))
        with self.assertRaisesRegex(ValueError, "rest-pose solve count"):
            compare(self.native, self.stock)
        for i, row in enumerate(rows, 1):
            row["weight_batches"] = i
        save()
        self.assertEqual(compare(self.native, self.stock)["rumoca"]["weight_batches"], 3)
        for row in rows:
            del row["weight_batches"]
        save()
        spec_file.write_text(json.dumps({**spec, "physics": "rumoca-cuda", "reuse_contacts": True}))
        with self.assertRaisesRegex(ValueError, "reuse counter"):
            compare(self.native, self.stock)
        for i, row in enumerate(rows, 1):
            row["reused_contacts"] = 24*i-1
        save()
        self.assertEqual(compare(self.native, self.stock)["rumoca"]["reused_contacts"], 71)
        for i, value in [(0, 120), (1, 4), (2, 168)]:
            rows[i]["reused_contacts"] = value
            save()
            with self.assertRaisesRegex(ValueError, "reuse counter"):
                compare(self.native, self.stock)
            rows[i]["reused_contacts"] = 24*(i+1)-1
        for key in ("ticks", "refreshes", "peak_rows"):
            previous = rows[1].pop(key)
            save()
            with self.subTest(key=key), self.assertRaisesRegex(ValueError, "Incomplete native"):
                compare(self.native, self.stock)
            rows[1][key] = previous

    def test_mismatched_runs(self):
        spec_file = self.stock / "run.json"
        spec = json.loads(spec_file.read_text())
        for key, value in (("learner", "rumoca-cuda"), ("worlds", 5), ("record_worlds", 1),
                           ("physics", "rumoca-cuda"), ("capture", True)):
            spec_file.write_text(json.dumps({**spec, key: value}))
            with self.subTest(key=key), self.assertRaises(ValueError):
                compare(self.native, self.stock)

    def test_corrupt_or_incompatible_tensor(self):
        root = self.native / "initial"
        path = root / "layout.json"
        layout = json.loads(path.read_text())
        key = "actor/000/w3"
        (root / f"{key}.bin").write_bytes(b"")
        with self.assertRaisesRegex(ValueError, "Incorrect initial"):
            compare(self.native, self.stock)
        for shape, error in (([14, 128], "different weights"), ([128, 14], "complete Velocity2")):
            layout["fields"][key] = write_tensor(root, key, shape, 1)
            path.write_text(json.dumps(layout))
            with self.assertRaisesRegex(ValueError, error):
                compare(self.native, self.stock)

    def test_invalid_metrics(self):
        path = self.native / "metrics.jsonl"
        rows = path.read_text().splitlines()
        path.write_text("\n".join(rows[:2]))
        with self.assertRaises(ValueError):
            compare(self.native, self.stock)
        for key, value in (("steps", 1), ("elapsed", 0), ("value", float("nan"))):
            last = {**json.loads(rows[2]), key: value}
            path.write_text("\n".join(rows[:2] + [json.dumps(last)]))
            with self.subTest(key=key), self.assertRaises(ValueError):
                compare(self.native, self.stock)
