"""Compare time to a fixed policy score on the pinned MicroDuck benchmark."""

import argparse
from hashlib import file_digest
import json
import math
from pathlib import Path

from evaluate import FLAT_WALKING


def read(root, name):
    return json.loads((root / name).read_text())


def first_to_score(evaluation, threshold):
    times = []
    for checkpoint in evaluation["checkpoints"]:
        seconds = checkpoint["training_seconds"]
        score = checkpoint["score"]
        if not math.isfinite(seconds) or seconds <= 0 or not math.isfinite(score):
            raise ValueError("A benchmark checkpoint has an invalid time or score")
        if score >= threshold:
            times.append(seconds)
    return min(times, default=None)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("warp_task", type=Path)
    parser.add_argument("rumoca_task", type=Path)
    parser.add_argument("cold_export", type=Path)
    parser.add_argument("--score", type=float, required=True)
    args = parser.parse_args()
    if not math.isfinite(args.score):
        parser.error("the target score must be finite")
    warp, rumoca = [read(path, "metrics.json") for path in (args.warp_task, args.rumoca_task)]
    if (warp["backend"], rumoca["backend"]) != ("mujoco-warp", "rumoca"):
        raise ValueError("The comparison requires independent MuJoCo Warp and Rumoca training runs")
    for field in ("task", "gpu", "seed", "environments"):
        if warp[field] != rumoca[field]:
            raise ValueError(f"The training runs differ in {field}")
    for kind in ("env", "agent"):
        field = f"{kind}_config_sha256"
        if not warp.get(field) or warp[field] != rumoca.get(field):
            raise ValueError(f"Both runs must use the same recorded {kind} configuration")
    reference, candidate = [read(path, "evaluation.json") for path in (args.warp_task, args.rumoca_task)]
    if reference["protocol"] != candidate["protocol"]:
        raise ValueError("The policies must be measured with the same held-out protocol")
    if reference["protocol"]["task"] != warp["task"]:
        raise ValueError("The evaluation does not match the training task")
    if warp["task"] == FLAT_WALKING and "head_command_limits_rad" not in reference["protocol"].get("walking", {}):
        raise ValueError("Flat MicroDuck comparisons require held-out velocity and head-pose tracking scores")
    for run, evaluation in ((warp, reference), (rumoca, candidate)):
        scored = {item["checkpoint"]: item["training_seconds"] for item in evaluation["checkpoints"]}
        if scored != run["checkpoints"]:
            raise ValueError(f"Evaluate every saved checkpoint for {run['backend']} before comparing time to score")

    export = json.loads(args.cold_export.read_text())
    with args.cold_export.open("rb") as source:
        export_id = file_digest(source, "sha256").hexdigest()
    if rumoca.get("cold_export_sha256") != export_id:
        raise ValueError("The Rumoca training run must identify its own cold export")
    cold = export["cold_export_seconds"]
    if export["status"] != "complete" or not math.isfinite(cold) or cold <= 0:
        raise ValueError("The cold Rumoca export did not complete")
    ref_seconds = first_to_score(reference, args.score)
    candidate_seconds = first_to_score(candidate, args.score)
    speedup = ref_seconds / candidate_seconds if ref_seconds and candidate_seconds else None
    reference_rate, candidate_rate = (
        run["transitions"] / run["training_wall_seconds"] for run in (warp, rumoca)
    )
    result = {
        "task": warp["task"],
        "score_threshold": args.score,
        "cold_export_seconds": cold,
        "mujoco_seconds_to_score": ref_seconds,
        "rumoca_seconds_to_score": candidate_seconds,
        "training_speedup": speedup,
        "mujoco_transitions_per_second": reference_rate,
        "rumoca_transitions_per_second": candidate_rate,
        "transition_throughput_speedup": candidate_rate / reference_rate,
        "passed": cold <= 10.0 and speedup is not None and speedup >= 10.0,
    }
    print(json.dumps(result, indent=2))
    return 0 if result["passed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
