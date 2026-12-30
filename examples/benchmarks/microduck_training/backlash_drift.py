# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Check replay drift between independently captured Warp trajectories."""

import argparse
import json
from pathlib import Path

import numpy as np

from backlash_bindings import ADVANCED, MODEL
from backlash_probe import compare, contiguous_inputs
from backlash_witnesses import NARROW, reference_contacts
from velocity2_storage import STORAGE


def require_equal(a, b, name):
    if a.dtype != b.dtype or a.shape != b.shape or a.tobytes() != b.tobytes():
        raise ValueError(f"Reference input mismatch in {name}")
    if not np.isfinite(a).all():
        raise ValueError(f"Nonfinite reference input in {name}")


def check_models(reference, repeat):
    names = {f.name for f in reference.glob("m_*.npy")}
    required = {f"m_{key}.npy" for key in MODEL}
    if not required <= names or names != {f.name for f in repeat.glob("m_*.npy")}:
        raise ValueError("Reference captures have different or missing model fields")
    for name in sorted(names):
        require_equal(np.load(reference / name), np.load(repeat / name), name)
    return len(names)


def check_inputs(reference, repeat, frames):
    for key in ADVANCED:
        name = f"d0_{key}.npy"
        require_equal(np.load(reference / name), np.load(repeat / name), name)
    for tick in range(frames):
        a, b = (contiguous_inputs(p, tick) for p in (reference, repeat))
        for key, value in a.items():
            require_equal(value, b[key], f"tick {tick} {key}")


def metadata(path):
    meta = json.loads((path / "capture.json").read_text())
    if (meta["mode"] != "step" or meta["frames"] < 2 or len(meta["counts"]) != meta["frames"]
            or meta["worlds"] < 1 or meta["reset_storage"] != STORAGE):
        raise ValueError("Expected a consecutive step capture with per-world reset storage")
    return {k: meta[k] for k in ("task", "worlds", "frames", "mode", "reset_storage")}


def replay(reference, repeat):
    if reference.samefile(repeat):
        raise ValueError("Supply two different reference captures")
    meta = metadata(reference)
    if meta != metadata(repeat):
        raise ValueError("Reference capture configurations differ")
    models = check_models(reference, repeat)
    check_inputs(reference, repeat, meta["frames"])
    types = np.load(reference / "m_geom_type.npy")
    ticks = []
    for tick in range(meta["frames"]):
        contacts = [reference_contacts(p, tick, NARROW, types, meta["worlds"])[0]
                    for p in (reference, repeat)]
        fields = {}
        for name in (*ADVANCED, "sensordata", "qLD", "qLDiagInv", "qacc_smooth"):
            prefix = "after" if name in ADVANCED else "d"
            filename = f"{prefix}{tick}_{name}.npy"
            fields[name] = compare(np.load(repeat / filename), np.load(reference / filename))
        ticks.append(dict(contact_ids_equal=np.array_equal(*contacts), fields=fields))
    return dict(reference=reference.name, repeat=repeat.name, model_fields=models,
                capture=meta, ticks=ticks)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reference", type=Path)
    parser.add_argument("repeats", nargs="+", type=Path)
    parser.add_argument("--out", required=True, type=Path)
    args = parser.parse_args()
    if len({p.resolve() for p in args.repeats}) != len(args.repeats):
        parser.error("Each repeat must be a different capture")
    rows = [replay(args.reference, path) for path in args.repeats]
    with args.out.open("x") as out:
        json.dump(rows, out, indent=2, allow_nan=False)
        out.write("\n")
    for row in rows:
        last = row["ticks"][-1]["fields"]
        print(row["repeat"], "final relative L2",
              *(f"{key}={last[key]['relative_l2']:.4g}" for key in (*ADVANCED, "sensordata")))


if __name__ == "__main__":
    main()
