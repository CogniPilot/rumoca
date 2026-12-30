# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Time only the collision graph on copies of one captured teacher frame.

The CUDA events exclude setup, data transfers, warmup and validation. Reject
any missing/extra pairs or bit changes in the final replay. Replication
measures scheduling at fixed contact density, not training throughput.
"""

import argparse
import json
from pathlib import Path
from tempfile import TemporaryDirectory

import numpy as np
import torch

from backlash_broadphase import allocate, candidates, canonical
from backlash_probe import load_frame, run_probe
from backlash_witnesses import NARROW, actual_contacts, reference_contacts


def replicated(keys, worlds, copies):
    """Offset the world index while preserving the reference's canonical order."""
    if copies < 1 or worlds < 1 or copies * worlds > np.iinfo(np.int32).max:
        raise ValueError("Invalid world count")
    repeated = np.tile(keys, (copies, 1))
    repeated[:, 0] += np.repeat(np.arange(copies, dtype=np.int32) * worlds, len(keys))
    return repeated


def verify(args, stages, bindings, worlds):
    raw = np.load(args.fixture / f"d{args.tick}_candidates.npy", allow_pickle=False)
    expected = replicated(canonical(raw, worlds), worlds, args.copies)
    if not np.array_equal(candidates(bindings.data), expected):
        raise ValueError("Candidate mismatch")
    if len(stages) == 1:
        return len(expected), 0
    kinds = bindings.model["geom_type"].cpu().numpy()
    ids, values = reference_contacts(args.fixture, args.tick, stages, kinds, worlds)
    if not len(ids):
        raise ValueError("No active reference contact for selected stages")
    keys, actual = actual_contacts(bindings.data)
    if not np.array_equal(keys, replicated(ids, worlds, args.copies)):
        raise ValueError("Contact ID mismatch")
    target = np.tile(values, (args.copies, 1))
    if not np.array_equal(actual.view(np.uint32), target.view(np.uint32)):
        raise ValueError("Contact point, distance or frame bits changed")
    return len(expected), len(keys)


def profile(args, folder):
    if args.copies <= 0:
        raise ValueError("Expected a positive number of copies")
    stages = args.stages.split(",")
    bindings = load_frame(args.fixture, args.tick)
    worlds = len(bindings.data["qvel"])
    for key in ("qvel", "geom_xpos", "geom_xmat"):
        value = bindings.data[key]
        bindings.data[key] = value.repeat(args.copies, *([1] * (value.ndim - 1)))
    allocate(bindings, contacts=len(stages) > 1)
    samples = folder / "samples.json"
    workers = dict(threads=args.threads, limit=args.workers, budget_bytes=args.budget)
    run_probe(args.library, args.build, stages, bindings, workers=workers,
              timing=dict(repeats=args.repeats, output=str(samples)))
    pairs, contacts = verify(args, stages, bindings, worlds)
    times = json.loads(samples.read_text())
    if len(times) != args.repeats or not all(np.isfinite(t) and t > 0 for t in times):
        raise ValueError("Invalid GPU times")
    return dict(stages=stages, build=str(args.build), tick=args.tick, copies=args.copies,
                worlds=args.copies * worlds, workers=workers, candidates=pairs,
                contacts=contacts, bitwise=True, median_us=float(np.median(times)), samples_us=times)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ["fixture", "library", "build", "out"]:
        parser.add_argument("--" + name, type=Path, required=True)
    parser.add_argument("--tick", type=int, required=True)
    parser.add_argument("--copies", type=int, default=1)
    parser.add_argument("--stages", default="broadphase," + ",".join(NARROW),
                        choices=["broadphase", *("broadphase," + s for s in NARROW),
                                 "broadphase," + ",".join(NARROW)])
    parser.add_argument("--threads", type=int, help="Override automatic block width")
    parser.add_argument("--workers", type=int, help="Limit workers, rounded up to whole blocks")
    parser.add_argument("--budget", type=int, default=256 << 20, help="Bytes per worker pool")
    parser.add_argument("--repeats", type=int, default=7)
    args = parser.parse_args()
    with torch.cuda.stream(torch.cuda.Stream()), TemporaryDirectory() as folder:
        result = profile(args, Path(folder))
    with args.out.open("x") as out:
        json.dump(result, out, indent=2, allow_nan=False)
        out.write("\n")
    print(f"{result['worlds']} worlds, {result['contacts']} contacts, "
          f"median {result['median_us']:.2f} us")


if __name__ == "__main__":
    main()
