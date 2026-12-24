"""Fetch the pinned MicroDuck trainer and run its tasks on one GPU."""

import argparse
from hashlib import sha256
import json
import math
import os
from pathlib import Path
import subprocess
import sys

from evaluate import FLAT_WALKING

BENCHMARK = Path(__file__).resolve().parent
MANIFEST = json.loads((BENCHMARK / "manifest.json").read_text())


def checkout(path):
    if not path.exists():
        path.mkdir(parents=True)
        subprocess.run(["git", "init", "-q", str(path)], check=True)
        subprocess.run(
            ["git", "-C", str(path), "fetch", "--depth", "1", MANIFEST["repository"], MANIFEST["revision"]],
            check=True,
        )
        subprocess.run(["git", "-C", str(path), "checkout", "--detach", "-q", "FETCH_HEAD"], check=True)
    revision = subprocess.check_output(["git", "-C", str(path), "rev-parse", "HEAD"], text=True).strip()
    status = subprocess.check_output(["git", "-C", str(path), "status", "--porcelain", "--untracked-files=no"])
    if revision != MANIFEST["revision"] or status:
        raise ValueError("The training checkout must match the pinned revision and tracked files")


def record_manifest(out, upstream, profile, args):
    result = {
        "repository": MANIFEST["repository"],
        "revision": MANIFEST["revision"],
        "dependency_lock_sha256": sha256((upstream / "uv.lock").read_bytes()).hexdigest(),
        "profile": args.profile,
        "tasks": args.task,
        "seed": args.seed,
        "environments": profile["environments"],
        "iterations_override": profile.get("iterations"),
        "training_budget_seconds": args.seconds,
        "record_worlds": args.record_worlds,
        "goals": MANIFEST["goals"],
    }
    if args.device == "cpu":
        result["device"] = args.device
    if args.record_all_poses:
        result["record_all_poses"] = True
    if args.profile_rollout:
        result["profile_rollout"] = True
    if args.rumoca_implicit_kernel:
        result["rumoca_implicit_sha256"] = sha256(args.rumoca_implicit_kernel.read_bytes()).hexdigest()
    path = out / "manifest.json"
    if args.resume and path.exists() and json.loads(path.read_text()) != result:
        raise ValueError("A resumed benchmark must use the original manifest")
    path.write_text(json.dumps(result, indent=2) + "\n")


def run_tasks(python, out, profile, args):
    index = out / "results.json"
    previous = json.loads(index.read_text()) if args.resume and index.exists() else []
    results = {result["task"]: result for result in previous}
    for task in args.task:
        if results.get(task, {}).get("status") == "complete":
            continue
        if (out / "pause-after-task").exists():
            print("Benchmark paused before the next task", flush=True)
            return 0
        work = out / task
        if work.exists():
            attempts = out / "previous-attempts"
            attempts.mkdir(exist_ok=True)
            number = len(list(attempts.glob(f"{task}-*"))) + 1
            work.rename(attempts / f"{task}-{number}")
        work.mkdir()
        command = [
            str(python), str(BENCHMARK / "train_task.py"), task, str(work),
            "--environments", str(profile["environments"]), "--seed", str(args.seed), "--device", args.device,
        ]
        if "iterations" in profile:
            command += ["--iterations", str(profile["iterations"])]
        if args.seconds is not None:
            command += ["--seconds", str(args.seconds)]
        if args.profile == "smoke":
            command.append("--audit-gradients")
        if args.record_worlds:
            command += ["--record-worlds", str(args.record_worlds)]
        if args.record_all_poses:
            command.append("--record-all-poses")
        if args.profile_rollout:
            command.append("--profile-rollout")
        if args.rumoca_implicit_kernel:
            command += ["--rumoca-implicit-kernel", str(args.rumoca_implicit_kernel.resolve())]
        print(f"Training {task} ({args.profile})", flush=True)
        with (work / "train.log").open("w") as log:
            process = subprocess.run(command, cwd=work, stdout=log, stderr=subprocess.STDOUT)
        if process.returncode == 0:
            result = json.loads((work / "metrics.json").read_text())
            result["status"] = "complete"
        else:
            result = {"task": task, "status": "failed", "exit_code": process.returncode}
            print(f"Training failed for {task}. See {work / 'train.log'}", file=sys.stderr, flush=True)
        results[task] = result
        pending = index.with_suffix(".tmp")
        pending.write_text(json.dumps(list(results.values()), indent=2) + "\n")
        pending.replace(index)
    return 0 if all(result["status"] == "complete" for result in results.values()) else 1


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, nargs="?")
    parser.add_argument("--upstream", type=Path, default=Path("target/microduck-training/upstream"))
    parser.add_argument("--uv", default=os.environ.get("UV", "uv"))
    parser.add_argument("--no-sync", action="store_true", help="reuse the installed locked environment")
    parser.add_argument("--resume", action="store_true", help="reuse completed tasks from the same manifest")
    parser.add_argument("--profile", choices=("smoke", "full"), default="smoke")
    parser.add_argument("--device", choices=("cpu", "cuda"), default="cuda")
    parser.add_argument("--task", action="append", choices=MANIFEST["tasks"])
    parser.add_argument("--list", action="store_true")
    parser.add_argument("--seed", type=int, default=MANIFEST["seed"])
    parser.add_argument("--environments", type=int)
    parser.add_argument("--iterations", type=int)
    parser.add_argument("--seconds", type=float, help="training budget, checked after each PPO update")
    parser.add_argument("--record-worlds", type=int, default=0)
    parser.add_argument("--record-all-poses", action="store_true")
    parser.add_argument("--profile-rollout", action="store_true")
    parser.add_argument("--rumoca-implicit-kernel", type=Path,
                        help="Compare the emitted Rumoca implicit solve with the rest of mjlab held fixed")
    parser.add_argument("--cores", type=int, default=2)
    args = parser.parse_args()
    if args.list:
        print("\n".join(MANIFEST["tasks"]))
        return 0
    if args.output is None:
        parser.error("output is required")
    if args.task is None:
        args.task = [FLAT_WALKING]
    if args.rumoca_implicit_kernel is not None and args.task != [FLAT_WALKING]:
        parser.error("the compiled implicit solve is specialized for the pinned flat MicroDuck task")
    if args.device == "cpu" and (args.rumoca_implicit_kernel or args.profile_rollout):
        parser.error("the generated implicit kernel and rollout profiler require CUDA")
    if any(value is not None and value < 1 for value in (args.cores, args.environments, args.iterations)):
        parser.error("cores, environments, and iterations must be positive")
    if args.seconds is not None and (not math.isfinite(args.seconds) or args.seconds <= 0):
        parser.error("seconds must be positive and finite")
    if args.record_worlds < 0:
        parser.error("record-worlds must be nonnegative")
    if args.record_all_poses and args.record_worlds == 0:
        args.record_worlds = 8
    if args.task and len(set(args.task)) != len(args.task):
        parser.error("a task can only be selected once")

    available = sorted(os.sched_getaffinity(0))
    os.sched_setaffinity(0, available[:args.cores])
    for variable in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS"):
        os.environ[variable] = "1"
    os.environ.update(
        WANDB_MODE="disabled", HF_HUB_DISABLE_TELEMETRY="1",
        PYTHONUNBUFFERED="1", MUJOCO_GL="disable", LOCAL_RANK="0", RANK="0",
    )
    if args.device == "cpu":
        os.environ["CUDA_VISIBLE_DEVICES"] = ""
    else:
        os.environ.setdefault("CUDA_VISIBLE_DEVICES", "0")

    upstream = args.upstream.resolve()
    checkout(upstream)
    if not args.no_sync:
        uv = str(Path(args.uv).resolve()) if "/" in args.uv else args.uv
        subprocess.run([uv, "sync", "--frozen", "--python", "3.12"], cwd=upstream, check=True)
    python = upstream / ".venv" / "bin" / "python"
    registry = subprocess.check_output(
        [str(python), "-c", "import json; from mjlab.tasks.registry import list_tasks; print(json.dumps(list_tasks()))"],
        text=True,
    )
    task_ids = {name for name in json.loads(registry.splitlines()[-1]) if "MicroDuck" in name}
    if task_ids != set(MANIFEST["tasks"]):
        raise ValueError("The installed MicroDuck task registry differs from the benchmark manifest")
    out = args.output.resolve()
    out.mkdir(parents=True, exist_ok=args.resume)
    profile = dict(MANIFEST[args.profile])
    if args.environments is not None:
        profile["environments"] = args.environments
    if args.iterations is not None:
        profile["iterations"] = args.iterations
    record_manifest(out, upstream, profile, args)
    return run_tasks(python, out, profile, args)


if __name__ == "__main__":
    sys.exit(main())
