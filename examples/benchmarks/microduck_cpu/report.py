#!/usr/bin/env python3
"""Read the raw matched replay reports without pooling independent wall times."""
import argparse
import collections
import csv
import hashlib
import json
import math
from pathlib import Path
import statistics
import struct
import xml.etree.ElementTree as ET


EXPECTED_HISTOGRAM = {0: 78, 1: 396, 2: 546, 3: 151, 4: 361, 5: 4}
TRACE_RECORDS = 64 * 24
TIMED_STEPS = 60 * TRACE_RECORDS


def print_refs(path):
    root = ET.parse(path).getroot()
    refs = {entry.attrib["name"]: entry.attrib["valueReference"]
            for entry in root.find("ModelVariables")}
    token = root.attrib["instantiationToken"]
    print(f"static const char model_token[] = {json.dumps(token)};")
    for name in ("q", "v", "warm", "effort", "result"):
        print(f"enum {{ vr_{name} = {int(refs[name])} }};")


def timing(path, engine):
    report = path.with_suffix(".txt").read_text()
    if engine == "native":
        wall = float(report)
    else:
        values = json.loads(report)
        if values["steps"] != TIMED_STEPS:
            raise ValueError(f"Unexpected replay length in {path}")
        wall = values["usPerStep"]
    with path.with_suffix(".csv").open() as counters:
        samples = {row[2]: int(row[0]) for row in csv.reader(counters)
                   if len(row) > 4 and row[2] in ("instructions:u", "cycles:u")
                   and float(row[4]) >= 99.9}
    return (wall, samples["cycles:u"], samples["instructions:u"])


def describe(ratios):
    return {
        "pairs": len(ratios),
        "median_rumoca_over_reference": statistics.median(ratios),
        "rumoca_wins": sum(ratio < 1 for ratio in ratios),
        "min_ratio": min(ratios),
        "max_ratio": max(ratios),
    }


def paired(out, engine):
    columns = ("wall_us_per_step", "whole_process_cycles", "whole_process_instructions")
    totals = [[] for _ in columns]
    per_core = {}
    for core in sorted(out.glob("core-*")):
        samples = [[] for _ in columns]
        for candidate in sorted(core.glob("rumoca-*.txt")):
            trial = candidate.stem.removeprefix("rumoca-")
            rumoca = timing(candidate, "rumoca")
            reference = timing(core / f"{engine}-{trial}", engine)
            for collection, current, previous in zip(samples, rumoca, reference, strict=True):
                collection.append(current / previous)
        per_core[core.name] = dict(zip(columns, map(describe, samples), strict=True))
        for pooled, sample in zip(totals, samples, strict=True):
            pooled.extend(sample)
    return {"combined": dict(zip(columns, map(describe, totals), strict=True)),
            "per_core": per_core}


def trace_check(out):
    trace = (out / "rumoca/run/walking-trace.bin").read_bytes()
    fixture = (out / "rumoca/native-fixture.bin").read_bytes()
    records = list(struct.iter_unpack("<62d", trace))
    if len(records) != TRACE_RECORDS:
        raise ValueError("Unexpected number of trace records")
    counts = collections.Counter(int(row[0]) for row in records)
    if counts != EXPECTED_HISTOGRAM:
        raise ValueError(f"Unexpected contact counts: {dict(counts)}")
    if (out / "rumoca/run/trace.log").read_text() != "Unconverged steps: 0 of 1536\n":
        raise ValueError("Replay did not report convergence on all steps")
    reference = list(struct.iter_unpack("<41d", fixture[-64 * 41 * 8:]))
    observed = [row[1:42] for row in records[23::24]]
    if any(not math.isfinite(value) for row in observed for value in row):
        raise ValueError("Replay contains a nonfinite final state")
    position = max(abs(r - o) for target, replay in zip(reference, observed, strict=True)
                   for r, o in zip(target[:21], replay[:21], strict=True))
    velocity = max(abs(r - o) for target, replay in zip(reference, observed, strict=True)
                   for r, o in zip(target[21:], replay[21:], strict=True))
    if not (position <= 1e-12 and velocity <= 1e-12):
        raise ValueError(f"Final state diverged from MuJoCo: position {position}, velocity {velocity}")
    return {"steps": len(records), "contact_counts": counts,
            "max_final_position_error": position, "max_final_velocity_error": velocity,
            "sha256": hashlib.sha256(trace).hexdigest()}


def comparison(out):
    result = {
        "trace": trace_check(out),
    }
    if any(out.glob("core-*")):
        result["separate_processes_vs_mujoco"] = paired(out, "native")
        if (out / "baseline").exists():
            result["separate_processes_vs_baseline_rumoca"] = paired(out, "baseline")
    result["same_process_vs_mujoco"] = same_process(out / "same-process.tsv")
    result["free_motion_same_process_vs_mujoco"] = same_process(out / "free-same-process.tsv")
    return result


def same_process(path):
    with path.open() as samples:
        rows = list(csv.DictReader(samples, delimiter="\t"))

    def ratio(row, name):
        current = float(row[f"rumoca_{name}_us"])
        reference = float(row[f"native_{name}_us"])
        if not all(math.isfinite(value) and value > 0 for value in (current, reference)):
            raise ValueError(f"Invalid paired timing in {path}: {row}")
        return current / reference

    return {
        name: describe([ratio(row, name) for row in rows])
        for name in ("wall", "cpu")
    }


def historical(results):
    pairs = []
    for path in sorted(results.glob("separate-core-*.tsv")):
        with path.open() as samples:
            pairs.extend(csv.DictReader(samples, delimiter="\t"))
    separate = {
        label: describe([float(row[f"cpu-private-factors_{suffix}"]) /
                         float(row[f"native_{suffix}"]) for row in pairs])
        for label, suffix in (("wall_us_per_step", "us"), ("whole_process_cycles", "cycles"),
                              ("whole_process_instructions", "instructions"))
    }
    return {"separate_processes_vs_mujoco": separate,
            "same_process_vs_mujoco": same_process(results / "same-process-core-11.tsv")}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, nargs="?")
    parser.add_argument("--refs", type=Path)
    parser.add_argument("--historical", type=Path)
    args = parser.parse_args()
    if args.refs:
        print_refs(args.refs)
    elif args.historical:
        print(json.dumps(historical(args.historical), indent=2))
    elif args.output:
        print(json.dumps(comparison(args.output), indent=2))
    else:
        parser.error("provide a result directory, --historical, or --refs")


if __name__ == "__main__":
    main()
