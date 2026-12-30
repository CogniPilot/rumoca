# SPDX-License-Identifier: Apache-2.0
# Copyright 2025 The Newton Developers.
# Copyright 2026 CogniPilot Foundation.
"""Offline binary32 audit of Warp 3.8.1 sparse inertia and implicit damping.

Adapted from mujoco_warp/_src/smooth.py, _factor_i_sparse and
_solve_LD_sparse_fused. Run with --fixture pointing to backlash_capture.py
output. The factor launch flattens (world, edge) independently at each level.
At most 33 edges fit in two consecutive warps. Test both whole-warp delivery
orders independently at every destination, with ascending lanes in each.
Then replay the inferred orders from mass and force alone. Successful replay
demonstrates a possible per-address serialization, not deterministic GPU
equivalence. Other legal atomic interleavings can fail this limited test.
This diagnostic is independent of the training and simulation drivers.
"""

import argparse
import json
from collections import Counter
from pathlib import Path

import numpy as np


def _exact(actual, expected):
    return np.array_equal(actual.view(np.uint32), expected.view(np.uint32))


def _order(groups, reverse):
    return reversed(groups) if reverse else groups


def _accumulate(start, groups, reverse):
    value = start
    for group in _order(groups, reverse):
        for term in group:
            value = np.float32(value + term)
    return value


class Pattern:
    """Independent symbolic construction from a parent-ordered free tree."""

    def __init__(self, parents):
        if not 1 <= len(parents) <= 34 or parents[0] != -1:
            raise ValueError("expected one root and at most 34 velocity coordinates")
        self.rows = []
        self.levels = []
        self.diag = []
        for child, parent in enumerate(parents):
            if child and not 0 <= parent < child:
                raise ValueError("expected a parent-ordered tree")
            chain = list(self.rows[parent]) if child else []
            start = self.diag[-1] + 1 if child else 0
            self.rows.append({j: start + offset for offset, j in enumerate(chain + [child])})
            self.diag.append(start + len(chain))
            for depth, ancestor in enumerate(chain):
                if depth == len(self.levels):
                    self.levels.append([])
                self.levels[depth].append((ancestor, child, start + depth))
        self.cells = self.diag[-1] + 1
        self.from_mass = np.array([p for row in self.rows for p in reversed(row.values())])

    def check(self, path):
        expected = {
            "M_rowadr": [min(row.values()) for row in self.rows],
            "M_rownnz": list(map(len, self.rows)),
            "M_colind": [i for row in self.rows for i in row],
            "mapM2M": self.from_mass,
            "qLD_all_updates": [node for group in self.levels for node in group],
            "qLD_level_offsets": np.cumsum([0] + list(map(len, self.levels))),
        }
        for name, value in expected.items():
            array = np.load(path / f"m_{name}.npy", allow_pickle=False)
            if array.dtype != np.int32 or not np.array_equal(array, value):
                raise ValueError(f"invalid sparse schedule {name}")

    def groups(self, world):
        """Partition each destination's writes by original launch warp."""
        destinations = [[] for _ in self.rows]
        for level in self.levels:
            last_warp = {}
            for ordinal, (row, child, slot) in enumerate(level):
                warp = (world * len(level) + ordinal) // 32
                if last_warp.get(row) != warp:
                    destinations[row].append([])
                    last_warp[row] = warp
                destinations[row][-1].append((child, slot))
        return destinations


def _choose_column(pattern, groups, matrix, lower, col, choices):
    # Within a single column the raw value before normalization can round
    # to the same multiplier under both orders. Backtrack over distinct raw
    # values, using the same one at every ancestor of this source.
    rows = [r for r in reversed(range(len(pattern.rows))) if col in pattern.rows[r]]
    raw = {}

    def visit(index):
        if index == len(rows):
            return True
        row = rows[index]
        cell = pattern.rows[row][col]
        terms = [[-lower[slot] * raw[child] for child, slot in warp] for warp in groups[row]]
        tried = set()
        for reverse in ((False, True) if len(terms) == 2 else (False,)):
            value = _accumulate(matrix[cell], terms, reverse)
            if value.view(np.uint32) in tried:
                continue
            tried.add(value.view(np.uint32))
            normalized = value if row == col else value / lower[pattern.diag[row]]
            if not _exact(normalized, lower[cell]):
                continue
            raw[row] = value
            choices[cell] = reverse
            if visit(index + 1):
                return True
        return False

    if not visit(0):
        raise ValueError(f"no matching two-warp factor order for column {col}")


def factor(pattern, mass, world, choices):
    """Compute the full factor without consulting any recorded outputs."""
    matrix = mass[pattern.from_mass].copy()
    groups = pattern.groups(world)
    for row in reversed(range(len(pattern.rows))):
        # Each child contributes to the complete prefix ending at this row.
        for col, cell in pattern.rows[row].items():
            terms = []
            for warp in groups[row]:
                updates = []
                for child, slot in warp:
                    pivot = matrix[pattern.diag[child]]
                    updates.append(-(matrix[slot] / pivot) * matrix[pattern.rows[child][col]])
                terms.append(updates)
            matrix[cell] = _accumulate(matrix[cell], terms, choices[cell])
        for warp in groups[row]:
            for child, slot in warp:
                matrix[slot] /= matrix[pattern.diag[child]]
    return matrix, np.float32(1) / matrix[pattern.diag]


def solve(pattern, lower, inverse, force, reverse):
    """The solve uses a separate block per world, independent of the factor launch."""
    x = force.copy()
    for level in reversed(pattern.levels):
        for warp in _order([level[:32], level[32:]], reverse):
            for row, child, slot in warp:
                x[row] -= lower[slot] * x[child]
    x *= inverse
    for level in pattern.levels:
        for row, child, slot in level:
            x[child] -= lower[slot] * x[row]
    return x


def audit(pattern, world, system):
    mass, target, inverse, force, acceleration = system
    shapes = [pattern.cells, pattern.cells] + [len(pattern.rows)] * 3
    for array, width in zip(system, shapes, strict=True):
        if array.shape != (width,) or array.dtype != np.float32 or not np.isfinite(array).all():
            raise ValueError("expected finite one-dimensional binary32 vectors")
    if np.any(target[pattern.diag] <= 0):
        raise ValueError("nonpositive factor diagonal")

    groups = pattern.groups(world)
    choices = np.zeros(pattern.cells, dtype=bool)
    matrix = mass[pattern.from_mass]
    for col in range(len(pattern.rows)):
        _choose_column(pattern, groups, matrix, target, col, choices)

    lower, diagonal = factor(pattern, mass, world, choices)
    if not _exact(lower, target) or not _exact(diagonal, inverse):
        raise ValueError("independent factor or inverse diagonal replay failed")
    for reverse in (False, True):
        if _exact(solve(pattern, lower, diagonal, force, reverse), acceleration):
            return choices, reverse
    raise ValueError("both solve warp orders failed")


def _system(path, tick, worlds, implicit):
    before = f"d{tick}_"
    after = f"after{tick}_"
    if implicit:
        names = [after + "implicit_" + k for k in ("mass", "lower", "inverse")]
        names += [before + "Ma", after + "implicit_acceleration"]
    else:
        names = [before + k for k in ("qM", "qLD", "qLDiagInv", "qfrc_smooth", "qacc_smooth")]
    arrays = []
    for i, name in enumerate(names):
        array = np.load(path / f"{name}.npy", allow_pickle=False)
        if array.shape != ((worlds, 1, 335) if i < 2 else (worlds, 34)):
            raise ValueError(f"unexpected capture layout for {name}")
        arrays.append(array.reshape(worlds, -1))
    return zip(*arrays, strict=True)


def run(path, implicit):
    info = json.loads((path / "capture.json").read_text())
    worlds = info["worlds"]
    if worlds < 1 or info["frames"] < 1:
        raise ValueError("empty capture")
    parents = np.load(path / "m_dof_parentid.npy", allow_pickle=False)
    if parents.dtype != np.int32 or parents.shape != (34,):
        raise ValueError("expected the 34-axis Velocity2 model")
    pattern = Pattern(parents)
    pattern.check(path)
    report = Counter()
    for tick in range(info["frames"]):
        for world, system in enumerate(_system(path, tick, worlds, implicit)):
            try:
                choices, reverse = audit(pattern, world, system)
            except ValueError as err:
                raise ValueError(f"tick {tick} world {world}: {err}") from err
            report.update(worlds=1, factor_entries=pattern.cells, inverse_entries=len(parents),
                          acceleration_entries=len(parents), second_warp_first=int(choices.sum()),
                          reverse_solves=int(reverse))
    return report


def _advance(rate, acceleration, dt):
    # Integration.advanceVelocity specifies one rounded binary32 FMA. A
    # NumPy multiply followed by an add would round the product first.
    import ctypes

    fma = ctypes.CDLL(None).fmaf
    fma.argtypes = [ctypes.c_float] * 3
    fma.restype = ctypes.c_float
    return np.asarray([fma(a, dt, v) for a, v in zip(acceleration, rate, strict=True)], np.float32)


def _metrics(actual, target):
    difference = actual.astype(np.float64) - target
    norm = np.linalg.norm(difference)
    denominator = np.linalg.norm(target.astype(np.float64))
    return dict(unequal_bits=int(np.count_nonzero(actual.view(np.uint32) != target.view(np.uint32))),
                maximum_abs=float(np.max(np.abs(difference))),
                relative_l2=float(norm / denominator if denominator else norm))


def integration(path, comparison):
    """Contrast recomputed stock scratch with one legal native block schedule.

    The step discarded its original damped factor. Capture recomputes it
    independently. Using the recomputation in the exact velocity update can
    therefore disagree with the step. Separately test a fixed second-warp-
    first hypothesis for native factor and solve, using the measured summary
    only to check the predicted errors, never to compute the velocity.
    """
    meta = json.loads((path / "capture.json").read_text())
    worlds = meta["worlds"]
    checks = json.loads(comparison.read_text())["groups"]["integration"]
    if meta["mode"] != "step" or not checks or len(checks) != meta["frames"]:
        raise ValueError("expected matching full isolated integration checks")
    pattern = Pattern(np.load(path / "m_dof_parentid.npy", allow_pickle=False))
    dt = np.load(path / "m_timestep.npy", allow_pickle=False)
    if dt.shape != (1,) or dt.dtype != np.float32 or not 0 < dt[0] < np.inf:
        raise ValueError("invalid timestep")
    rows = []
    for tick, reference in enumerate(checks):
        initial = np.load(path / f"d{tick}_qvel.npy", allow_pickle=False)
        target = np.load(path / f"after{tick}_qvel.npy", allow_pickle=False)
        for x in (initial, target):
            if x.shape != (worlds, 34) or x.dtype != np.float32 or not np.isfinite(x).all():
                raise ValueError("invalid velocity state")
        replay = np.empty_like(target)
        hypothesis = np.empty_like(target)
        for w, (mass, _, _, force, accel) in enumerate(_system(path, tick, worlds, True)):
            replay[w] = _advance(initial[w], accel, dt[0])
            # The native block starts every world on lane zero.
            lower, inverse = factor(pattern, mass, 0, np.ones(pattern.cells, dtype=bool))
            hypothesis[w] = _advance(initial[w], solve(pattern, lower, inverse, force, True), dt[0])
        predicted = _metrics(hypothesis, target)
        matches = all(reference["qvel"][k] == v for k, v in predicted.items())
        rows.append(dict(tick=tick, recomputed_stock=_metrics(replay, target),
                         second_warp_first=predicted, matches_native_summary=matches))
    return dict(summary_matches=sum(x["matches_native_summary"] for x in rows), ticks=rows)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--fixture", type=Path, required=True)
    parser.add_argument("--implicit", action="store_true", help="Include implicit damping after step")
    parser.add_argument("--compare-integration", type=Path,
                        help="Compare predicted velocity errors to backlash_probe.py check JSON")
    args = parser.parse_args()
    result = {"inertia": run(args.fixture, False)}
    if args.implicit or args.compare_integration:
        result["implicit"] = run(args.fixture, True)
    if args.compare_integration:
        result["velocity"] = integration(args.fixture, args.compare_integration)
    print(json.dumps(result, indent=2))
