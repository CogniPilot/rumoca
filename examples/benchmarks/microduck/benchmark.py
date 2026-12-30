# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Time the same Pollen flat PPO workload on two backends, one process at a time."""

import argparse
import json
import math
import os
from pathlib import Path
import subprocess
import sys

from evaluate import FLAT_WALKING
from run import BENCHMARK, MANIFEST, checkout

HERE = Path(__file__).resolve().parent


def read(path):
    return json.loads(path.read_text())


def measurements(folder, layout, updates, batch):
    spec = read(folder / "layout.json")
    if spec["environments"] != batch or spec["seconds_per_frame"] != 0.02:
        raise ValueError("Unexpected Pollen control frequency or environment count")
    for key in ("worlds", "action_width", "columns", "positions", "velocities", "all_pose_stride"):
        if spec[key] != layout[key]:
            raise ValueError(f"Rollout layouts differ in {key}")
    times = []
    with (folder / "index.jsonl").open() as records:
        for i, line in enumerate(records):
            row = json.loads(line)
            seconds = row["training_elapsed_seconds"]
            if (row["iteration"] != i or row["frames"] != 24 or row["total_steps"] != 24 * batch * (i+1)
                    or not math.isfinite(seconds) or seconds <= (times[-1] if times else 0)):
                raise ValueError(f"Inconsistent rollout window {i} in {folder}")
            times.append(seconds)
    if len(times) != updates or updates < 2:
        raise ValueError("Expected equal, completed runs with at least two PPO updates")
    return dict(seconds=times[-1], first_update_seconds=times[0],
                steps_per_second=24 * batch * updates / times[-1],
                warm_steps_per_second=24 * batch * (updates-1) / (times[-1] - times[0]))


def compare(native, reference):
    run, warp = read(native / "run.json"), read(reference / "metrics.json")
    batch, updates = run["worlds"], run["updates"]
    if (run["task"] != FLAT_WALKING or warp["task"] != FLAT_WALKING or run.get("resume")
            or warp.get("warm_start_sha256") or warp["backend"] != "mujoco-warp"
            or warp["gpu"] != run["gpu"] or warp["seed"] != run["seed"]
            or warp["iterations"] != updates or warp["environments"] != batch
            or warp["recorded_worlds"] != run["record_worlds"] or not run["record_worlds"]):
        raise ValueError("Expected a matched pair of fresh Pollen PPO runs")
    for key, package in (("mujoco", "mujoco"), ("mujoco_warp", "mujoco-warp"), ("warp", "warp-lang")):
        if run["packages"][package] != warp[key + "_version"]:
            raise ValueError(f"Different {package} versions")
    if read(reference / "rollout" / "layout.json")["backend"] != "mujoco-warp":
        raise ValueError("Expected stock MuJoCo Warp rollouts")
    layout = read(native / "rollouts" / "layout.json")
    if (layout["backend"] != "rumoca-cuda" or layout["worlds"] != list(range(run["record_worlds"]))
            or layout["action_width"] != 15 or layout["all_pose_stride"] is not None):
        raise ValueError("Expected a 15-motor native Pollen capture")
    left = measurements(native / "rollouts", layout, updates, batch)
    right = measurements(reference / "rollout", layout, updates, batch)
    rows = [json.loads(line) for line in (native / "metrics.jsonl").read_text().splitlines()]
    if (len(rows) != updates or rows[-1]["elapsed"] != left["seconds"]
            or any(r["update"] != i+1 or r["ticks"] != 96*(i+1) or r["steps"] != 24*batch*(i+1)
                   or r["refreshes"] != 24*(i+1) for i, r in enumerate(rows))):
        raise ValueError("Unexpected number of Rumoca control or physics steps")
    for key in ("collection_seconds", "learning_seconds"):
        left[key] = sum(r[key] for r in rows)
        right[key] = warp[key]
    return dict(task=FLAT_WALKING, gpu=run["gpu"], seed=run["seed"], worlds=batch, updates=updates,
                recorded_worlds=run["record_worlds"], transitions=batch*updates*24,
                rumoca=left, mujoco_warp=right,
                speed_ratio=left["steps_per_second"]/right["steps_per_second"])


def run(args):
    upstream = Path(sys.prefix).resolve().parent
    if not (upstream / "uv.lock").is_file():
        raise ValueError("Run with the pinned Pollen checkout's .venv/bin/python")
    checkout(upstream)
    root = args.output.resolve()
    root.mkdir(parents=True)
    native, warp = root / "rumoca", root / "warp"
    warp.mkdir()
    env = dict(os.environ, WANDB_MODE="disabled", HF_HUB_DISABLE_TELEMETRY="1",
               PYTHONUNBUFFERED="1", MUJOCO_GL="disable", LOCAL_RANK="0", RANK="0",
               PYTHONPATH=os.pathsep.join([str(BENCHMARK), str(HERE)]))
    common = ["--seed", str(args.seed), "--record-worlds", str(args.record_worlds)]
    jobs = {
        "warp": [BENCHMARK / "train_task.py", FLAT_WALKING, warp, "--environments", str(args.worlds),
                 "--iterations", str(args.updates)],
        "rumoca": [HERE / "train.py", *(p.resolve() for p in (args.library, args.physics, args.learner, args.blas)),
                   native, "--worlds", str(args.worlds), "--updates", str(args.updates)],
    }
    for name in (("rumoca", "warp") if args.native_first else ("warp", "rumoca")):
        print(f"Running {name} with {args.worlds} worlds", flush=True)
        with (root / f"{name}.log").open("x") as log:
            subprocess.run([sys.executable, *jobs[name], *common], env=env, cwd=root,
                           stdout=log, stderr=subprocess.STDOUT, check=True)
    result = compare(native, warp)
    result.update(revision=MANIFEST["revision"], native_first=args.native_first)
    text = json.dumps(result, allow_nan=False, indent=2)
    (root / "comparison.json").write_text(text + "\n")
    print(text)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("library", "physics", "learner", "blas", "output"):
        parser.add_argument(key, type=Path)
    parser.add_argument("--worlds", type=int, default=4096)
    parser.add_argument("--updates", type=int, default=40)
    parser.add_argument("--record-worlds", type=int, default=64)
    parser.add_argument("--seed", type=int, default=42)
    parser.add_argument("--native-first", action="store_true")
    args = parser.parse_args()
    if not (1 <= args.record_worlds <= args.worlds <= 8192 and 2 <= args.updates <= 50000
            and 0 <= args.seed < 2**32):
        parser.error("Invalid batch, rollout recording, PPO budget or seed")
    run(args)


if __name__ == "__main__":
    main()
