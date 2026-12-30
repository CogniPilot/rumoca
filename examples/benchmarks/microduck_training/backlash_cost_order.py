# SPDX-License-Identifier: Apache-2.0
# Copyright 2025 The Newton Developers.
# Copyright 2026 CogniPilot Foundation.
"""Audit the sm_86 reduction order of MuJoCo Warp 3.8.1 Newton row costs.

Use --fixture <backlash_capture --mode step directory> --trace <directory>.
Pass --capture-scene <original MJB> once to collect a synchronized pass trace
on CUDA. Without this option the check runs offline with NumPy alone.

Pass --check-substitution both when capturing and replaying to also check
each binary32 triangular solve against the recorded Mgrad. This requires
libm fmaf. It isolates the panel schedule by holding the factor and gradient
fixed, so differences in upstream atomic order cannot cancel solve errors.

This tests possible per-destination serializations. The counterfactual keeps
all measured states fixed and varies only cost delivery between warps. It
reports where that alone could trigger an earlier stop. It cannot establish
that any particular execution used that order or that two runs are equal.
"""

import argparse
import json
from functools import lru_cache
from pathlib import Path

import numpy as np


def _record(model, data, check_substitution):
    """Adapted from solver._solve, reading each pass outside timed runs."""
    import warp as wp
    from mujoco_warp._src import solver

    ctx = solver.create_solver_context(model, data)
    wp.copy(data.qacc, data.qacc_warmstart)
    solver.init_context(model, data, ctx, grad=True)
    wp.launch(solver.solve_init_search, dim=(data.nworld, model.nv), inputs=[ctx.Mgrad],
              outputs=[ctx.search, ctx.search_dot])
    steps = wp.empty((data.nworld, model.opt.ls_iterations), dtype=wp.float32)
    live = wp.full((1,), value=data.nworld, dtype=wp.int32)
    sizes = data.nefc.numpy()
    n = int(sizes.max())
    passes = []
    for step in range(model.opt.iterations + 1):
        if step:
            solver._solver_iteration(model, data, ctx, steps, live)
        wp.synchronize_device()
        passes.append(dict(qacc=data.qacc.numpy(), cost=ctx.cost.numpy(), gauss=ctx.gauss.numpy(),
                           residual=ctx.Jaref.numpy()[:, :n], state=data.efc.state.numpy()[:, :n]))
        if check_substitution:
            passes[-1].update(lower=np.tril(ctx.hfactor.numpy()[:, :34, :34]),
                              gradient=ctx.grad.numpy().reshape(data.nworld, -1)[:, :34],
                              solved=ctx.Mgrad.numpy().reshape(data.nworld, -1)[:, :34])
        if ctx.done.numpy().all():
            break
    if not ctx.done.numpy().all():
        raise ValueError("unfinished solver context")
    return dict(counts=sizes, iters=data.solver_niter.numpy(),
                **{k: np.stack([row[k] for row in passes], axis=1) for k in passes[0]})


def capture(args, info):
    import warp as wp
    from backlash_repeat import _restore, _setup

    args.trace.mkdir(parents=True, exist_ok=False)
    wp.config.enable_backward = False
    with wp.ScopedDevice("cuda:0"):
        model, data = _setup(args.capture_scene, args.fixture, info["worlds"])
        for tick in range(info["frames"]):
            _restore(args.fixture, tick, data)
            snapshot = _record(model, data, args.check_substitution)
            np.savez_compressed(args.trace / f"d{tick}.npz", **snapshot)


def _load(path):
    with np.load(path, allow_pickle=False) as data:
        if "target" not in data:
            return dict(data)
        # Also accept the full 14,752-float per-pass instrumentation trace.
        a = data["target"]
        if a.shape[-1] != 14752:
            raise ValueError("unexpected trace layout")
        return dict(counts=data["counts"], iters=data["ti"], qacc=a[:, :, :34],
                    gradient=a[:, :, 102:136], solved=a[:, :, 136:170],
                    lower=a[:, :, 1500:2656].reshape(*a.shape[:2], 34, 34),
                    cost=a[:, :, 170], gauss=a[:, :, 171], residual=a[:, :, 2700:4200],
                    state=a[:, :, 5700:7200])


def emission_order(dry, states):
    """Indices of unilateral, dry quadratic, positive and negative reductions.

    update_constraint_efc splits three times. The observed sm_86 issue order
    is the smaller path first, with fall-through winning ties. The outer vote
    includes satisfied contact rows that only exit after that branch.
    """
    negative = np.count_nonzero(states[:dry] == 2)
    positive = np.count_nonzero(states[:dry] == 3)
    quadratic = dry - negative - positive
    inner = [1, 2] if quadratic <= positive else [2, 1]
    friction = [3] + inner if negative < quadratic + positive else inner + [3]
    return [0] + friction if len(states) - dry <= dry else friction + [0]


def _groups(world, dry, states, residual, weight, loss, fixed):
    # Scalar pyramids, limits and friction loss. No equality or cone rows.
    n = len(states)
    if not (np.isin(states[:dry], [1, 2, 3]).all() and np.isin(states[dry:], [0, 1]).all()):
        raise ValueError("unexpected constraint state")
    half = np.float32(0.5)
    threshold = half * (loss / weight)
    cost = np.where(states == 1, half * weight * residual * residual,
                    -loss * np.where(states == 2, threshold + residual, threshold - residual))
    kind = np.where(np.arange(n) >= dry, 0, np.where(states == 1, 1, 5 - states))
    begin = 0
    groups = []
    while begin < n:
        end = min(n, begin + 32 - (world * 1500 + begin) % 32)
        order = range(4) if fixed else emission_order(max(0, min(dry, end) - begin), states[begin:end])
        instructions = []
        for branch in order:
            active = (kind[begin:end] == branch) & (states[begin:end] != 0)
            if active.any():
                instructions.append(cost[begin:end][active])
        if instructions:
            groups.append(instructions)
        begin = end
    if len(groups) > 3:
        raise ValueError("this exhaustive audit supports up to three contributing warps")
    return groups


def _possible(groups, gauss):
    """Interleave warps while preserving instruction order and ascending lanes."""
    @lru_cache(None)
    def visit(counts):
        if not any(counts):
            return {np.float32(0)}
        results = set()
        for warp, end in enumerate(counts):
            if end:
                remaining = counts[:warp] + (end - 1,) + counts[warp + 1:]
                for value in visit(remaining):
                    for term in groups[warp][end - 1]:
                        value = np.float32(value + term)
                    results.add(value)
        return results

    costs = {x + gauss for x in visit(tuple(map(len, groups)))}
    visit.cache_clear()
    return costs


def _audit_world(tick, w, trace, arrays, totals):
    n = int(trace["counts"][w])
    dry = int(arrays["nf"][w])
    end = int(trace["iters"][w])
    if n != arrays["nefc"][w] or not 0 <= dry <= n <= 1500 or not 1 <= end <= 30:
        raise ValueError("inconsistent row or iteration count")
    weight = arrays["efc_D"][w, :n]
    loss = arrays["efc_frictionloss"][w, :n]
    if np.any(weight <= 0):
        raise ValueError("nonpositive row weight")
    denominator = arrays["meaninertia"][w] * np.float32(34)
    tolerance = arrays["tolerance"][w]
    qacc = trace["qacc"][w]
    previous = set()
    events = []
    for step in range(end + 1):
        state = trace["state"][w, step, :n]
        raw = trace["residual"][w, step, :n]
        gauss = trace["gauss"][w, step]
        observed = trace["cost"][w, step]
        fixed = _possible(_groups(w, dry, state, raw, weight, loss, True), gauss)
        costs = _possible(_groups(w, dry, state, raw, weight, loss, False), gauss)
        totals["passes"] += 1
        totals["fixed"] += int(observed in fixed)
        totals["divergent"] += int(observed in costs)
        if not (np.isfinite(observed) and np.isfinite(gauss)):
            raise ValueError("nonfinite solver trace")
        # The measured gradient cannot have terminated this pass. Test
        # the independent cost branch of solve_done with the same scale.
        if 0 < step < end and (min(previous) - max(costs)) / denominator < tolerance:
            error = float(np.max(np.abs(qacc[end] - qacc[step])))
            events.append(dict(tick=tick, world=w, step=step, final_step=end, max_abs_qacc=error,
                               observed=float(observed), highest=float(max(costs)),
                               lowest_previous=float(min(previous))))
        if step and step < end:
            costs = {v for v in costs if (max(previous) - v) / denominator >= tolerance}
            if not costs:
                raise ValueError(f"no continuing path at {tick=} {w=} {step=}")
        previous = costs
    return events


@lru_cache(maxsize=1)
def _fmaf():
    import ctypes

    fma = ctypes.CDLL(None).fmaf
    fma.argtypes = [ctypes.c_float] * 3
    fma.restype = ctypes.c_float
    return fma


def _broadcast(lower, rhs, transpose):
    """Replay ordered 16-column panels using scalar binary32 FMA."""
    fma = _fmaf()
    a = lower.T if transpose else lower
    x = rhs.copy()
    for begin in ([32, 16, 0] if transpose else [0, 16, 32]):
        end = min(begin + 16, 34)
        ids = list(reversed(range(begin, end))) if transpose else list(range(begin, end))
        previous = range(end, 34, 16) if transpose else range(0, begin, 16)
        lanes = x[ids]
        for first in previous:
            for lane, row in enumerate(ids):
                dot = np.float32(0)
                for col in range(first, min(first + 16, 34)):
                    dot = fma(a[row, col], x[col], dot)
                lanes[lane] -= np.float32(dot)
        # Invariant at pivot u: all later rows have consumed exactly the
        # first u solved columns. Broadcast the scaled pivot once to each.
        for u, col in enumerate(ids):
            lanes[u] *= np.float32(1) / a[col, col]
            for lane in range(u + 1, len(ids)):
                lanes[lane] = fma(-a[ids[lane], col], lanes[u], lanes[lane])
        x[ids] = lanes
    return x


def _check_substitution(trace, w):
    if not {"lower", "gradient", "solved"}.issubset(trace):
        raise ValueError("recapture using --check-substitution")
    count = int(trace["iters"][w]) + 1
    if not 1 <= count <= 31:
        raise ValueError("invalid solve count")
    for step in range(count):
        lower, rhs, expected = (trace[k][w, step] for k in ("lower", "gradient", "solved"))
        if (lower.shape != (34, 34) or rhs.shape != (34,) or expected.shape != (34,)
                or any(v.dtype != np.float32 or not np.isfinite(v).all() for v in (lower, rhs, expected))
                or not np.all(np.diag(lower) > 0)):
            raise ValueError(f"invalid solve trace at {w=} {step=}")
        forward = _broadcast(lower, rhs, False)
        actual = _broadcast(lower, forward, True)
        different = np.flatnonzero(actual.view(np.uint32) != expected.view(np.uint32))
        if different.size:
            raise ValueError(f"triangular solve mismatch at {w=} {step=} axis={different[0]}")
    return 34 * count


def audit(args, info):
    totals = dict(passes=0, fixed=0, divergent=0)
    events = []
    model = {}
    for key in ("meaninertia", "tolerance"):
        v = np.load(args.fixture / f"m_{key}.npy", allow_pickle=False)
        if v.dtype != np.float32 or not np.isfinite(v).all() or np.any(v <= 0):
            raise ValueError(f"invalid {key}")
        model[key] = np.broadcast_to(v, (info["worlds"],))
    for tick in range(info["frames"]):
        trace = _load(args.trace / f"d{tick}.npz")
        arrays = {k: np.load(args.fixture / f"d{tick}_{k}.npy", allow_pickle=False)
                  for k in ("nefc", "nf", "efc_D", "efc_frictionloss")}
        arrays.update(model)
        if len(trace["counts"]) != info["worlds"]:
            raise ValueError("trace world count mismatch")
        for world in range(info["worlds"]):
            events.extend(_audit_world(tick, world, trace, arrays, totals))
            if args.check_substitution:
                matched = _check_substitution(trace, world)
                totals["solved_components"] = totals.get("solved_components", 0) + matched
    return dict(**totals, early_stops=sorted(events, key=lambda e: -e["max_abs_qacc"]))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--fixture", type=Path, required=True)
    parser.add_argument("--trace", type=Path, required=True)
    parser.add_argument("--capture-scene", type=Path)
    parser.add_argument("--check-substitution", action="store_true")
    args = parser.parse_args()
    info = json.loads((args.fixture / "capture.json").read_text())
    if info["frames"] < 1 or info["worlds"] < 1:
        raise ValueError("empty fixture")
    if args.capture_scene:
        capture(args, info)
    report = audit(args, info)
    print(json.dumps(report, indent=2, allow_nan=False))
    if report["passes"] != report["divergent"]:
        raise SystemExit("some recorded costs were outside this delivery model")


if __name__ == "__main__":
    main()
