#!/usr/bin/env python3
'''Fail a pinned MicroDuck step benchmark when either scene loses.'''
import json
import math
from pathlib import Path
from statistics import median
import struct
import sys


def positive(value):
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"invalid timing sample {value!r}")
    return value


def cpu(root):
    data = json.loads((root / "summary.json").read_text())
    result = {}
    for scene, key in (
        ("free", "free_motion_same_process_vs_mujoco"),
        ("contact", "same_process_vs_mujoco"),
    ):
        sample = data[key]["cpu"]
        if sample["pairs"] != 12:
            raise ValueError(f"{scene}: expected twelve CPU timing pairs")
        result[scene] = positive(sample["median_rumoca_over_reference"])
    return result


def trace(path):
    values = struct.unpack("<1032f", path.read_bytes())
    if not all(map(math.isfinite, values)):
        raise ValueError(f"nonfinite trajectory in {path}")
    return values


def gpu_scene(root, scene):
    ratios = []
    for run in range(1, 6):
        current = trace(root / f"rumoca-{run}.f32")
        reference = trace(root / f"warp-{run}.f32")
        for index, (a, b) in enumerate(zip(current, reference, strict=True)):
            tolerance = 1e-5 if index % 43 < 22 else 1e-4
            if abs(a - b) > tolerance:
                raise ValueError(f"{scene} pair {run}: trajectory mismatch at cell {index}: {a} vs {b}")
        candidate = [positive(float(line.split()[1])) for line in
                     (root / f"rumoca-{run}.tsv").read_text().splitlines()]
        oracle = json.loads((root / f"warp-{run}.log").read_text().splitlines()[-1])
        contacts = oracle["contacts"]
        if (oracle["worlds"] != 1024 or oracle["steps"] != 24 or len(contacts) != 24
                or bool(max(contacts)) != (scene == "contact")):
            raise ValueError(f"{scene} pair {run}: unexpected reference workload")
        samples = [positive(value) for value in oracle["timings_us"]]
        if len(candidate) != 10 or len(samples) != 10:
            raise ValueError(f"{scene} pair {run}: expected ten samples from each engine")
        ratios.append(median(candidate) / median(samples))
    return median(ratios)


def main():
    backend, directory = sys.argv[1:]
    root = Path(directory)
    if backend == "cpu":
        ratios = cpu(root)
    elif backend == "gpu":
        ratios = {scene: gpu_scene(root / scene, scene) for scene in ("free", "contact")}
    else:
        raise ValueError(f"unknown backend {backend}")
    result = {
        "backend": backend,
        "rumoca_over_mujoco": ratios,
        "passed": all(ratio < 1.0 for ratio in ratios.values()),
    }
    report = json.dumps(result, indent=2)
    (root / "gate.json").write_text(report + "\n")
    print(report)
    return 0 if result["passed"] else 1


if __name__ == "__main__":
    sys.exit(main())
