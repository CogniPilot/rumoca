# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""CPU tests for the Pollen benchmark's comparison and timing boundaries."""

import json
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest

from benchmark import FLAT_WALKING, compare


def save(path, value):
    path.write_text(json.dumps(value))


def rows(path, data):
    path.write_text("".join(json.dumps(line) + "\n" for line in data))


class MatchedRuns(unittest.TestCase):
    def setUp(self):
        tmp = TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.native, self.reference = Path(tmp.name)/"native", Path(tmp.name)/"reference"
        common = dict(task=FLAT_WALKING, gpu="test GPU", seed=42)
        layout = dict(worlds=[0, 1], environments=64, action_width=15, velocities=21,
                      positions=22, columns=["qpos", "qvel", "policy_action", "reward", "done"],
                      seconds_per_frame=0.02, all_pose_stride=None)
        for folder, engine, times in (
            (self.native/"rollouts", "rumoca-cuda", (2, 3)),
            (self.reference/"rollout", "mujoco-warp", (3, 6)),
        ):
            folder.mkdir(parents=True)
            save(folder/"layout.json", dict(layout, backend=engine))
            rows(folder/"index.jsonl", [dict(iteration=i, frames=24, total_steps=1536*(i+1),
                                             training_elapsed_seconds=s) for i, s in enumerate(times)])
        packages = {"mujoco": "3.10.0", "warp-lang": "1.12.0", "mujoco-warp": "3.8.1"}
        save(self.native/"run.json", dict(common, worlds=64, updates=2, packages=packages, record_worlds=2))
        self.metrics = dict(common, backend="mujoco-warp", environments=64, iterations=2, recorded_worlds=2,
                            mujoco_version="3.10.0", warp_version="1.12.0", mujoco_warp_version="3.8.1",
                            collection_seconds=4, learning_seconds=1)
        save(self.reference/"metrics.json", self.metrics)
        rows(self.native/"metrics.jsonl", [dict(update=i, steps=1536*i, ticks=96*i, refreshes=24*i,
                                                elapsed=i+1, collection_seconds=1, learning_seconds=.25)
                                           for i in (1, 2)])

    def test_counts_decisions_once_and_uses_the_whole_batch(self):
        stats = compare(self.native, self.reference)
        self.assertEqual(stats["transitions"], 3072)
        self.assertEqual(stats["rumoca"]["steps_per_second"], 1024)
        self.assertEqual(stats["rumoca"]["warm_steps_per_second"], 1536)
        self.assertEqual(stats["mujoco_warp"]["steps_per_second"], 512)
        self.assertEqual(stats["speed_ratio"], 2)

    def test_rejects_different_experiments(self):
        for key, other in dict(seed=43, gpu="other", iterations=3, environments=128, recorded_worlds=1,
                               task="standup", warm_start_sha256="loaded", mujoco_warp_version="4.1").items():
            with self.subTest(key=key):
                save(self.reference/"metrics.json", {**self.metrics, key: other})
                with self.assertRaises(ValueError):
                    compare(self.native, self.reference)

    def test_rejects_truncated_rollout(self):
        index = self.reference/"rollout"/"index.jsonl"
        index.write_text(index.read_text().splitlines()[0] + "\n")
        with self.assertRaisesRegex(ValueError, "completed runs"):
            compare(self.native, self.reference)


if __name__ == "__main__":
    unittest.main()
