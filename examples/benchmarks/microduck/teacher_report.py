# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Compare a from-scratch Velocity2 run with Pollen's Warp and RSL-RL baseline."""

import argparse
import csv
import hashlib
import json
import math
from pathlib import Path


TASK = "Mjlab-Velocity2-Rough-Backlash-MicroDuck"


def read(path):
    return json.loads(path.read_text())


def checked_run(run):
    spec = read(run / "run.json")
    if spec.get("reset_storage") != "per-world-reset-v1":
        raise ValueError("Recapture the Velocity2 run with independent per-world reset storage")
    return spec


def check_initial(run, spec):
    root = run / "initial"
    layout = read(root / "layout.json")
    if any(layout[key] != spec[key] for key in ("worlds", "seed")):
        raise ValueError("Initial batch metadata differs from the run")
    fields = layout["fields"]
    expected = {"actor/000/std_param": [14]}
    for name, width, out in (("actor", 61, 14), ("critic", 76, 1)):
        expected[name] = [spec["worlds"], width]
        for i, size in enumerate((512, 256, 128, out)):
            expected[f"{name}/000/w{i}"] = [size, width]
            expected[f"{name}/000/b{i}"] = [size]
            width = size
    if {key: meta["shape"] for key, meta in fields.items()} != expected:
        raise ValueError("Expected both complete Velocity2 networks")
    for name, meta in fields.items():
        buf = (root / f"{name}.bin").read_bytes()
        if (meta["dtype"] != "<f4" or len(buf) != 4*math.prod(meta["shape"])
                or hashlib.sha256(buf).hexdigest() != meta["sha256"]):
            raise ValueError(f"Incorrect initial tensor {name}")
    return layout


def device_samples(run):
    """The paired command samples the entire GPU from process launch through exit."""
    path = run / "gpu.tsv"
    if not path.exists():
        return None
    with path.open() as f:
        samples = list(csv.DictReader(f, delimiter="\t"))
    times = [int(row["unix_ms"]) for row in samples]
    if (len(times) < 2 or times[-1] <= times[0]
            or any(a > b for a, b in zip(times, times[1:]))):
        raise ValueError("Invalid GPU sample interval")
    peak = {key: max(int(row[key]) for row in samples)
            for key in ("used_mib", "other_compute_processes", "other_compute_mib")}
    return dict(count=len(samples), start_ms=times[0], end_ms=times[-1],
                interval_s=(times[-1]-times[0])/1000, peak=peak)


def training_order(native, reference):
    """Derive the measured order from the clocks around each child process."""
    if native is None and reference is None:
        return None
    if native is None or reference is None:
        raise ValueError("GPU samples are missing for one trainer")
    if reference["end_ms"] <= native["start_ms"]:
        return "stock-first"
    if native["end_ms"] <= reference["start_ms"]:
        return "native-first"
    raise ValueError("Paired GPU sampling intervals overlap")


def measure(run, spec):
    batch = spec["worlds"]*24
    rows = [json.loads(line) for line in (run / "metrics.jsonl").read_text().splitlines()]
    if len(rows) != spec["updates"] or len(rows) < 2:
        raise ValueError("Need two or more completed updates per learner")
    previous = 0
    reused = 0
    batches = 0
    for i, row in enumerate(rows, start=1):
        if spec["physics"] == "rumoca-cuda" and (
                row.get("ticks") != 4*24*i or row.get("refreshes") != 24*i
                or not 0 < row.get("peak_rows", 0) <= 1500):
            raise ValueError(f"Incomplete native physics at update {i}")
        if spec.get("reuse_contacts", False):
            hits = row.get("reused_contacts")
            if (spec["physics"] != "rumoca-cuda" or type(hits) is not int
                    or not reused <= hits <= reused + 120 - int(i == 1)):
                raise ValueError(f"Invalid contact reuse counter at update {i}")
            reused = hits
        elif "reused_contacts" in row:
            raise ValueError("Unexpected contact reuse counter")
        if spec.get("reset_weights", False):
            count = row.get("weight_batches")
            if (spec["physics"] != "rumoca-cuda" or type(count) is not int
                    or not batches + int(row["terminations"] > 0) <= count <= batches + 24):
                raise ValueError(f"Invalid rest-pose solve count at update {i}")
            batches = count
        elif "weight_batches" in row:
            raise ValueError("Unexpected rest-pose solve count")
        if (row["update"] != i or row["steps"] != batch*i or row["elapsed"] <= previous
                or not 0 <= row["terminations"] <= batch
                or min(row["learning_seconds"], row["collection_seconds"]) <= 0
                or not all(math.isfinite(row[key]) for key in (
                    "mean_reward", "elapsed", "learning_seconds", "collection_seconds",
                    "learning_rate", "value", "surrogate", "entropy"))):
            raise ValueError(f"Invalid teacher metrics at update {i}")
        previous = row["elapsed"]
    seconds = rows[-1]["elapsed"]
    first = rows[0]["elapsed"]
    return dict(seconds=seconds, first_update_seconds=first, reused_contacts=reused, weight_batches=batches,
                device_samples=device_samples(run),
                steps_per_second=batch*len(rows)/seconds,
                warm_steps_per_second=batch*(len(rows)-1)/(seconds-first),
                warm_learning_seconds=sum(row["learning_seconds"] for row in rows[1:]),
                warm_collection_seconds=sum(row["collection_seconds"] for row in rows[1:]),
                final_reward=rows[-1]["mean_reward"],
                terminations=sum(row["terminations"] for row in rows))


def compare(rumoca, stock):
    a, b = map(checked_run, (rumoca, stock))
    reuse = a.pop("reuse_contacts", False)
    weights = a.pop("reset_weights", False)
    if type(weights) is not bool:
        raise ValueError("Invalid rest-pose mode")
    if type(reuse) is not bool:
        raise ValueError("Invalid contact reuse mode")
    if (a.pop("learner") != "rumoca-cuda" or b.pop("learner") != "rsl-rl"
            or a["physics"] not in ("mujoco-warp", "rumoca-cuda")
            or b["physics"] != "mujoco-warp" or {**a, "physics": b["physics"]} != b
            or a["task"] != TASK or a["capture"]
            or a["record_worlds"] or a["seed"] != 42 or not 0 < a["worlds"] <= 4096
            or a["iterations"] != 10000 or not 0 < a["updates"] <= a["iterations"]
            or a["packages"]["mujoco-warp"] != "3.8.1" or a["packages"]["rsl-rl-lib"] != "5.0.1"):
        raise ValueError("Expected matched teacher runs without capture or pose recording")
    if check_initial(rumoca, a) != check_initial(stock, b):
        raise ValueError("Learners started with different weights or observations")
    x, y = measure(rumoca, dict(a, reuse_contacts=reuse, reset_weights=weights)), measure(stock, b)
    order = training_order(x["device_samples"], y["device_samples"])
    scope = ("Rumoca physics and PPO vs MuJoCo Warp and RSL-RL" if a["physics"] == "rumoca-cuda"
             else "shared MuJoCo Warp physics, learner comparison only")
    return dict(scope=scope, training_order=order, rumoca_physics=a["physics"], stock_physics=b["physics"],
                reuse_contacts=reuse, reset_weights=weights,
                recipe=b, transitions=a["updates"]*24*a["worlds"], rumoca=x, rsl_rl=y,
                throughput_ratio=x["steps_per_second"]/y["steps_per_second"],
                reported_warm_collection_ratio=y["warm_collection_seconds"]/x["warm_collection_seconds"],
                reported_warm_learner_ratio=y["warm_learning_seconds"]/x["warm_learning_seconds"])


def validate_evaluations(a, x, y):
    profile = a.get("command_profile")
    if "command_profile" in a and profile != "forward-0.25-neutral-v1":
        raise ValueError("Unknown evaluation command profile")
    for row in (x, y):
        if "curriculum_step" in a or "curriculum_step" in row:
            step = a.get("curriculum_step")
            if (type(step) is not int or not 0 <= step <= 240000 or row.get("curriculum_step") != step
                    or row.get("checkpoint_step") != (row["iteration"] + 1) * 24):
                raise ValueError("Unexpected frozen evaluation curriculum step")
        if profile and (row.get("commanded_m_s") != .25 or row["moving_samples"] != row["valid_samples"]
                        or not row["valid_samples"]):
            raise ValueError("Expected uninterrupted 0.25 m/s commands")
        if (row["worlds"] != a["worlds"]
                or not math.isclose(row["seconds"], a["evaluation_steps"] * 0.02)
                or not 0 <= row["survivors_with_two_transfers"] <= row["survivors"] <= a["worlds"]
                or not 0 <= row["moving_samples"] <= row["valid_samples"] <= a["worlds"] * a["evaluation_steps"]
                or set(row["initial_sha256"]) != {"actor_obs", "action", "command"}):
            raise ValueError("Invalid frozen teacher metrics")


def compare_frozen(rumoca, stock):
    """Only compare plant responses when the starting policy and commands agree."""
    a, b = map(checked_run, (rumoca, stock))
    if (a.get("physics") != "rumoca-cuda" or b.get("physics") != "mujoco-warp"
            or {**a, "physics": b["physics"]} != b or a["task"] != TASK
            or a["learner"] != "frozen-rsl-rl" or a["seed"] != 42
            or a["reset_seed"] != 43 or a["updates"] != 0):
        raise ValueError("Expected matched frozen teacher runs")
    x, y = [read(run / "evaluation.json") for run in (rumoca, stock)]
    for key in ("initial_sha256", "checkpoint_sha256", "iteration"):
        if x[key] != y[key]:
            raise ValueError(f"Frozen policy mismatch in {key}")
    validate_evaluations(a, x, y)
    report = dict(scope="Frozen policy response on rough terrain", rumoca=x, warp=y)
    if "command_profile" in a:
        report["command_profile"] = a["command_profile"]
    if "curriculum_step" in a:
        report["curriculum_step"] = a["curriculum_step"]
    return report


def compare_policies(rumoca, stock, native_score, stock_score):
    """Evaluate the final weights of both training runs under a shared simulator."""
    result = compare(rumoca, stock)
    recipe = result["recipe"]
    a, b = map(checked_run, (native_score, stock_score))
    expected = dict(recipe, learner="frozen-rsl-rl", worlds=a["worlds"], updates=0,
                    evaluation_steps=a["evaluation_steps"], reset_seed=43)
    if "command_profile" in a:
        expected["command_profile"] = a["command_profile"]
    if "curriculum_step" in a:
        expected["curriculum_step"] = a["curriculum_step"]
    if a != expected or b != expected or a["worlds"] <= 0 or not 0 < a["evaluation_steps"] <= 1000:
        raise ValueError("Both learned policies require the same held-out Warp evaluation")
    x, y = [read(run / "evaluation.json") for run in (native_score, stock_score)]
    validate_evaluations(a, x, y)
    last = recipe["updates"] - 1
    for run, score in ((rumoca, x), (stock, y)):
        digest = hashlib.sha256((run / f"model_{last}.pt").read_bytes()).hexdigest()
        if score["checkpoint_sha256"] != digest or score["iteration"] != last:
            raise ValueError("Evaluation did not use the final checkpoint of the measured run")
    for key in ("actor_obs", "command"):
        if x["initial_sha256"][key] != y["initial_sha256"][key]:
            raise ValueError(f"Held-out resets differ in {key}")
    result["held_out"] = dict(protocol=a, rumoca=x, rsl_rl=y)
    return result


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--frozen", action="store_true")
    mode.add_argument("--scores", nargs=2, type=Path, metavar=("RUMOCA_SCORE", "STOCK_SCORE"),
                      help="Compare both final policies on identical held-out Warp resets")
    parser.add_argument("rumoca", type=Path)
    parser.add_argument("stock", type=Path)
    args = parser.parse_args()
    report = compare_frozen if args.frozen else compare
    if args.scores:
        report = compare_policies
    print(json.dumps(report(args.rumoca, args.stock, *(args.scores or [])), indent=2, allow_nan=False))
