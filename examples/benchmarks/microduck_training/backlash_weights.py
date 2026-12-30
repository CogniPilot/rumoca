"""Compare Velocity2 derived weights at the same randomized qpos0."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

import argparse
import json
from pathlib import Path

import numpy as np
import torch

from backlash_probe import compare, load_frame, run_probe
from velocity2_storage import STORAGE


OUTPUTS = {"rest_dof": "dof_invweight0", "rest_body": "body_invweight0", "rest_motor": "actuator_acc0"}


def allocate(bindings):
    for field, target in OUTPUTS.items():
        bindings.data[field] = torch.empty_like(bindings.model[target])


def validate_fixture(info):
    if info.get("reset_storage") != STORAGE or info["worlds"] < 2:
        raise ValueError("Recapture at least two independently randomized worlds")


def compare_weights(actual, reference):
    if actual.shape[0] != reference.shape[0] or actual.shape[0] < 2:
        raise ValueError("Expected one output row per randomized world")
    rows = [compare(a, b) for a, b in zip(actual, reference, strict=True)]
    return dict(compare(actual, reference), max_world_l2=max(r["relative_l2"] for r in rows))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("library", "build", "fixture", "out"):
        parser.add_argument("--" + name, type=Path, required=True)
    args = parser.parse_args()
    info = json.loads((args.fixture / "capture.json").read_text())
    validate_fixture(info)
    fields = {}
    with torch.cuda.stream(torch.cuda.Stream()):
        bindings = load_frame(args.fixture, 0)
        m, d = bindings.model, bindings.data
        allocate(bindings)
        d["qpos"].copy_(m["qpos0"])
        for key in (*OUTPUTS.keys(), "qLD", "qLDiagInv", "qM"):
            d[key].fill_(float("nan"))
        run_probe(args.library, args.build, ("kinematics", "inertia"), bindings, reset_weights=True)
        for key, target in OUTPUTS.items():
            fields[target] = compare_weights(d[key].cpu().numpy(), m[target].cpu().numpy())
        # io.py reduces the mass diagonal in ascending DOF order.
        diagonal = d["qM"][:, 0, m["dof_Madr"].long()].cpu().numpy()
        mean = np.add.accumulate(diagonal, axis=1)[:, -1] / np.float32(diagonal.shape[1])
        fields["meaninertia"] = compare_weights(mean[:, None], m["meaninertia"].cpu().numpy()[:, None])
    passed = all(row["max_world_l2"] <= 1e-6 for row in fields.values())
    report = dict(worlds=info["worlds"], passed=passed, tolerance=1e-6, fields=fields)
    with args.out.open("x") as file:
        json.dump(report, file, indent=2, allow_nan=False)
    for key, row in fields.items():
        print(key, row["max_world_l2"], row["unequal_bits"])
    if not passed:
        raise SystemExit("Native rest-pose mismatch")


if __name__ == "__main__":
    main()
