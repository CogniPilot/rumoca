"""Compare generated upper Hessian entries with deterministic Warp captures."""

import argparse
import json
from pathlib import Path

import numpy as np
import warp as wp

from cuda_replay import ClockSolver, export_cuda, slot_range
from reference import check_gpu_versions

FIXTURE = "Agibot089SparseNewtonHessian"
QUADRATIC = 1


def inertia_matrix(trace, step, padded):
    mass = trace["M"][step]
    indices = trace["mass_tile_indices"]
    coordinates = len(indices)
    row, column = np.triu_indices(coordinates)
    packed = indices[row, column]
    matrix = np.zeros((padded, padded), dtype=np.float32)
    active = (packed >= 0) & (packed < len(mass))
    matrix[row[active], column[active]] = mass[packed[active]]
    padding = np.arange(coordinates, padded)
    matrix[padding, padding] = 1
    return matrix


def pack_group(trace, step, group, matrix_indices):
    head = trace["jtdaj_adr"][step, group]
    stop = head + trace["jtdaj_nrow"][step, group]
    width = trace["J_rownnz"][step, head]
    address = trace["J_rowadr"][step, head]
    axis = trace["J_colind"][step, 0, address:address + width]
    if len(np.unique(axis)) != width or (axis < 0).any() or (axis >= len(matrix_indices)).any():
        raise RuntimeError("Invalid sparse group column support")
    rows = np.arange(head, stop)
    offsets = trace["J_rowadr"][step, rows]
    locations = offsets[:, None] + np.arange(width)
    columns = trace["J_colind"][step, 0, locations]
    if (trace["J_rownnz"][step, rows] != width).any() or not (columns == axis).all():
        raise RuntimeError("Sparse group rows have different support")
    quadratic = trace["initial_state"][step, rows] == QUADRATIC
    active = rows[quadratic]
    left, right = np.triu_indices(width)
    cell = matrix_indices[axis[left], axis[right]]
    jacobian = trace["J"][step, 0, locations[quadratic]]
    return cell, jacobian[:, left].T, jacobian[:, right].T, trace["D"][step, active]


def inputs_for_step(trace, step, layout):
    padded = trace["initial_h"].shape[-1]
    row, column = np.triu_indices(padded)
    capacity, members = layout["shapes"]["left"]
    matrix_indices = np.zeros((padded, padded), dtype=np.int32)
    matrix_indices[row, column] = matrix_indices[column, row] = np.arange(len(row))
    left = np.zeros((len(row), capacity, members), dtype=np.float32)
    right = np.zeros_like(left)
    weight = np.zeros_like(left)
    rows = np.zeros((len(row), capacity), dtype=np.int32)
    groups = np.zeros(len(row), dtype=np.int32)
    for group in range(trace["jtdaj_nblock"][step]):
        entries, a, b, d = pack_group(trace, step, group, matrix_indices)
        count = len(d)
        if count == 0:
            continue
        slots = groups[entries]
        if count > members or (slots >= capacity).any():
            raise RuntimeError("Captured groups exceed the replay fixture's capacity")
        left[entries, slots, :count] = a
        right[entries, slots, :count] = b
        weight[entries, slots, :count] = d
        rows[entries, slots] = count
        groups[entries] += 1

    friction = np.zeros(len(row), dtype=np.float32)
    friction_row = trace["dof_frictionadr"][step]
    quadratic = (friction_row >= 0) & (trace["initial_state"][step, friction_row] == QUADRATIC)
    axes = np.flatnonzero(quadratic)
    friction[matrix_indices[axes, axes]] = trace["D"][step, friction_row[quadratic]]
    inertia = inertia_matrix(trace, step, padded)[row, column]
    inputs = np.full((len(row), layout["p_scalars"]), np.nan, dtype=np.float64)
    for name, values in (("inertia", inertia), ("diagonalFriction", friction), ("groups", groups)):
        inputs[:, layout["bindings"][name]["P"]["index"]] = values
    for name, values in (("left", left), ("right", right), ("weight", weight), ("quadraticRows", rows)):
        flat = values.reshape(len(row), -1)
        inputs[:, slot_range(layout, name, "P", flat.shape[-1])] = flat
    return inputs


def evaluate(cubin, trace, description):
    if not trace["deterministic"].item():
        raise RuntimeError("Bitwise Hessian replay requires a deterministic capture")
    active = np.arange(trace["J_rowadr"].shape[1]) < trace["nefc"][:, None]
    if (trace["initial_state"][active] == 4).any():
        raise RuntimeError("Expected pyramidal constraints in the SONIC 089 fixture")

    layout = description["layout"]
    output = layout["bindings"]["value"]["P"]["index"]
    results = []
    with wp.ScopedDevice("cuda:0"):
        for step in range(len(trace["nefc"])):
            inputs = inputs_for_step(trace, step, layout)
            replay = ClockSolver(cubin, FIXTURE, inputs, description)
            try:
                replay.run()
                results.append(replay.p.numpy()[:, output].astype(np.float32))
                if (replay.status.numpy() < 0).any() or not np.isfinite(results[-1]).all():
                    raise RuntimeError("Generated Hessian replay returned unusable outputs")
            finally:
                replay.close()
    return np.stack(results)


def compare(trace, actual):
    row, column = np.triu_indices(trace["initial_h"].shape[-1])
    expected = trace["initial_h"][:, row, column]
    mismatches = actual.view(np.uint32) != expected.view(np.uint32)
    return {
        "steps": len(actual),
        "upper_entries": actual.size,
        "different_entries": int(np.count_nonzero(mismatches)),
        "max_absolute_error": float(np.max(np.abs(actual.astype(np.float64) - expected))),
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("trace", type=Path, nargs="+")
    parser.add_argument("--nvcc", default="nvcc")
    parser.add_argument("--sm", type=int, default=86)
    parser.add_argument("--cubin", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    cubin = args.cubin
    if cubin is None:
        args.compiler = args.compiler.resolve()
        args.msl = args.msl.resolve()
        args.output = args.output.resolve()
        args.output.mkdir()
        cubin = export_cuda(
            args, Path(__file__).with_name(FIXTURE + ".mo"), "agibot-089-sparse-newton-hessian",
            {"layout.json": Path(__file__).with_name("layout.json.jinja").read_text()},
            ptxas_options=("-Xptxas=-O0",),
        )
    description = json.loads(cubin.with_name("layout.json").read_text())
    failed = False
    for path in args.trace:
        with np.load(path) as archive:
            trace = dict(archive)
        metrics = compare(trace, evaluate(cubin, trace, description))
        print(json.dumps(dict(metrics, trace=str(path))), flush=True)
        failed |= metrics["different_entries"] != 0
    if failed:
        raise SystemExit("Initial sparse Newton Hessian failed bitwise comparison")


if __name__ == "__main__":
    main()
