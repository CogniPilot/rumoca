"""Compare the same verified step binaries in position-balanced rounds."""

import os
import subprocess

import metrics
from compare import digest


def orders(names):
    """Each executable appears twice in each position."""
    for sequence in (names, names[::-1]):
        for start in range(len(names)):
            yield sequence[start:] + sequence[:start]


def repeat(folder, inputs, expected):
    result = subprocess.run(
        [str(folder / "benchmark")],
        input=inputs,
        capture_output=True,
        cwd=folder,
        check=True,
        timeout=90,
    )
    reference = (folder / "nan.bin").read_bytes() + (
        folder / "outputs.bin"
    ).read_bytes()
    lines = result.stderr.decode().splitlines()
    if (
        result.stdout != reference
        or not lines
        or lines[0] != (folder / "ns_per_call.txt").read_text().splitlines()[0]
    ):
        raise ValueError(
            f"{folder.name} changed outputs or probe status during rotation"
        )
    stats = metrics.timings(lines, expected)
    return stats, result.stderr


def compare_rounds(directory, names, expected):
    """Use a single logical CPU where supported and restore the original mask."""
    inputs = (directory / "inputs.bin").read_bytes()
    previous = os.sched_getaffinity(0) if hasattr(os, "sched_getaffinity") else None
    cpu = max(previous) if previous else None
    executables = {name: digest(directory / name / "benchmark") for name in names}
    rounds = []
    try:
        if previous:
            os.sched_setaffinity(0, {cpu})
        for order in orders(names):
            rows = {}
            for name in order:
                stats, raw = repeat(directory / name, inputs, expected)
                path = directory / name / f"round-{len(rounds):02}.txt"
                with path.open("xb") as handle:
                    handle.write(raw)
                rows[name] = {
                    "wall_ns": stats["wall_ns"],
                    "cpu_ns": stats["cpu_ns"],
                    "raw_sha256": digest(path),
                }
            rounds.append({"order": order, "results": rows})
    finally:
        if previous:
            os.sched_setaffinity(0, previous)
    if any(digest(directory / n / "benchmark") != h for n, h in executables.items()):
        raise ValueError("AD binary changed during rotation")
    medians = {n: [r["results"][n]["wall_ns"]["median"] for r in rounds] for n in names}
    return {
        "logical_cpu": cpu,
        "binary_sha256": executables,
        "rounds": rounds,
        "wall_ns_round_medians": {
            n: metrics.distribution(v) for n, v in medians.items()
        },
        "paired_rumoca_over_peer": {
            n: metrics.distribution(
                [r / p for r, p in zip(medians["rumoca"], v, strict=True)]
            )
            for n, v in medians.items()
            if n != "rumoca"
        },
    }
