# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Measure repeatability of the stock 3.8.1 solver on saved sparse rows.

Runs the real Warp Newton solve with identical inputs on every repetition.
Compare both against the captured training step and the first repeat. A
changed convergence count can also change which worlds retain constraint
force at the end of a solve. Report mask changes alongside the raw error.
"""

import argparse
import json
from pathlib import Path

import numpy as np

from backlash_newton import model_arrays
from backlash_probe import compare

_INPUTS = ("qM", "qfrc_smooth", "qacc_smooth", "qacc_warmstart", "ne", "nf", "nl", "nefc",
           "efc_J_rownnz", "efc_J_rowadr", "efc_J_colind", "efc_J", "efc_D", "efc_aref",
           "efc_frictionloss", "efc_type", "efc_id")
_OUTPUTS = ("qacc", "Ma", "qfrc_constraint", "solver_niter", "efc_state", "efc_force")


def _setup(scene, fixture, worlds):
    import mujoco
    import mujoco_warp as mjw
    import warp as wp

    host = mujoco.MjModel.from_binary_path(str(scene))
    model = mjw.put_model(host)
    # Mjlab selects the parallel line search at runtime. Its setting is
    # not represented in the scene's MJB.
    model.opt.ls_parallel = True
    for name, value in model_arrays(model).items():
        target = np.load(fixture / f"m_{name}.npy", allow_pickle=False)
        if name in ("meaninertia", "tolerance"):
            # Reset randomization expands inertia to one entry per world.
            if (target.shape not in ((1,), (worlds,)) or target.dtype != np.float32
                    or not np.isfinite(target).all() or np.any(target <= 0)):
                raise ValueError(f"Invalid solver scalar {name}")
            destination = model.stat if name == "meaninertia" else model.opt
            setattr(destination, name, wp.array(target, dtype=wp.float32))
            continue
        actual = value.cpu().numpy()
        if (actual.shape != target.shape or actual.dtype != target.dtype
                or actual.tobytes() != target.tobytes()):
            raise ValueError(f"Solver model mismatch in {name}")
    return model, mjw.make_data(host, nworld=worlds, nconmax=200, njmax=1500, njmax_nnz=39028)


def _array(data, name):
    if name == "Ma":
        return data.efc.Ma
    if name.startswith("efc_"):
        return getattr(data.efc, name[4:])
    return getattr(data, name)


def _restore(fixture, tick, data):
    import warp as wp

    def load(name):
        return np.load(fixture / f"d{tick}_{name}.npy", allow_pickle=False)

    counts = load("nefc")
    if counts.shape != (data.nworld,) or np.any(counts < 0) or np.any(counts > data.njmax):
        raise ValueError(f"Invalid active row count at tick {tick}")
    for key in _INPUTS:
        dest = _array(data, key)
        value = load(key)
        if value.shape != dest.shape or value.dtype != wp.dtype_to_numpy(dest.dtype):
            raise ValueError(f"Unexpected layout of {key} at tick {tick}")
        dest.assign(value)
    return {k: load(k) for k in _OUTPUTS}, counts


def _read(data):
    # Copy CPU-backed views too, so the next solve cannot mutate the first result.
    return {k: _array(data, k).numpy().copy() for k in _OUTPUTS}


def _metrics(result, reference, counts):
    scores = {}
    for name, value in result.items():
        target = reference[name]
        if name in ("efc_force", "efc_state"):
            live = np.arange(value.shape[1])[None, :] < counts[:, None]
            value, target = value[live], target[live]
        if name in ("solver_niter", "efc_state"):
            # These small integers are exactly representable in binary32.
            if value.dtype != np.int32 or target.dtype != np.int32:
                raise ValueError(f"Expected int32 for {name}")
            value, target = value.astype(np.float32), target.astype(np.float32)
        scores[name] = compare(value, target)
    a, b = result["solver_niter"], reference["solver_niter"]
    changed = np.count_nonzero((a == a.max()) != (b == b.max()))
    scores["qfrc_constraint"]["last_mask_changes"] = int(changed)
    return scores


def _worst(samples):
    return {k: {m: max(d[k][m] for d in samples) for m in v} for k, v in samples[0].items()}


def _tick(model, data, fixture, tick, repeats):
    from mujoco_warp._src import solver

    reference, counts = _restore(fixture, tick, data)
    samples = []
    for _ in range(repeats):
        solver.solve(model, data)
        samples.append(_read(data))
    return dict(tick=tick, niter=[s["solver_niter"].tolist() for s in samples],
                captured=reference["solver_niter"].tolist(),
                vs_capture=_worst([_metrics(s, reference, counts) for s in samples]),
                vs_first=_worst([_metrics(s, samples[0], counts) for s in samples[1:]]))


def run(args):
    import warp as wp

    meta = json.loads((args.fixture / "capture.json").read_text())
    ticks = range(meta["frames"]) if args.ticks == "all" else [int(k) for k in args.ticks.split(",")]
    if not ticks or min(ticks) < 0 or max(ticks) >= meta["frames"] or args.repeats < 2:
        raise ValueError("Select available ticks and at least two repetitions")
    wp.config.enable_backward = False
    with wp.ScopedDevice(args.device):
        model, data = _setup(args.scene, args.fixture, meta["worlds"])
        rows = [_tick(model, data, args.fixture, i, args.repeats) for i in ticks]
    worst = {k: _worst([r[k] for r in rows]) for k in ("vs_capture", "vs_first")}
    return dict(device=args.device, source=str(args.fixture), scene=str(args.scene),
                worlds=meta["worlds"], repeats=args.repeats, ticks=rows, worst=worst)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scene", type=Path, required=True)
    parser.add_argument("--fixture", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--repeats", type=int, default=6)
    parser.add_argument("--ticks", default="all")
    parser.add_argument("--device", default="cuda:0")
    args = parser.parse_args()
    report = run(args)
    args.out.write_text(json.dumps(report, indent=2, allow_nan=False) + "\n")
    for kind, values in report["worst"].items():
        for name, metric in values.items():
            print(kind, name, f"worst rel L2 {metric['relative_l2']:.6g}",
                  f"max abs {metric['maximum_abs']:.6g} worst differing bits {metric['unequal_bits']}")


if __name__ == "__main__":
    main()
