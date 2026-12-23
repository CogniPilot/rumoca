"""Compare generated scalar Cholesky arithmetic with the captured cuSolverDx tile."""

import argparse
import json
from pathlib import Path

import numpy as np
import warp as wp

from cuda_replay import ClockSolver, export_cuda, slot_range
from reference import check_gpu_versions
from warp_inertia import residual

FIXTURE = "Agibot089InertiaArithmetic"


def packed_coordinates(indices, entries):
    rows, columns = np.where(np.triu(indices < entries))
    packed = indices[rows, columns]
    order = np.argsort(packed)
    if not np.array_equal(packed[order], np.arange(entries)):
        raise RuntimeError("The tile does not contain one upper coordinate per CSR entry")
    return columns[order] + 1, rows[order] + 1


def cases(trace, layout):
    entries = trace["packed_mass"].shape[-1]
    velocity_count = trace["solution"].shape[-1]
    row, column = packed_coordinates(trace["tile_indices"], entries)
    mass = trace["packed_mass"].reshape(-1, entries)
    rhs = trace["rhs"].reshape(-1, velocity_count)
    inputs = np.full((len(mass), layout["p_scalars"]), np.nan, dtype=np.float64)
    for name, values in (("mass", mass), ("row", row), ("column", column), ("rhs", rhs)):
        inputs[:, slot_range(layout, name, "P", values.shape[-1])] = values
    return inputs, slot_range(layout, "acceleration", "P", velocity_count)


def evaluate(cubin, inputs, cells, description):
    with wp.ScopedDevice("cuda:0"):
        solver = ClockSolver(cubin, FIXTURE, inputs, description)
        try:
            solver.run()
            actual = solver.p.numpy()[:, cells].astype(np.float32)
            if (solver.status.numpy() < 0).any() or not np.isfinite(actual).all():
                raise RuntimeError("Generated Cholesky replay returned unusable outputs")
        finally:
            solver.close()
    return actual


def compare(trace, actual):
    expected = trace["solution"]
    actual = actual.reshape(expected.shape)
    error = np.abs(expected.astype(np.float64) - actual)
    mismatches = expected.view(np.uint32) != actual.view(np.uint32)
    return {
        "systems": expected.shape[0] * expected.shape[1],
        "max_absolute_error": float(np.max(error)),
        "different_scalars": int(np.count_nonzero(mismatches)),
        "scalars": expected.size,
        "max_relative_residual": residual(dict(trace, solution=actual)),
        "reference_max_relative_residual": residual(trace),
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("trace", type=Path, nargs="+")
    parser.add_argument("--nvcc", default="nvcc")
    parser.add_argument("--sm", type=int, default=86)
    args = parser.parse_args()
    check_gpu_versions()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    args.output = args.output.resolve()
    args.output.mkdir()
    cubin = export_cuda(
        args, Path(__file__).with_name(FIXTURE + ".mo"), "agibot-089-inertia-arithmetic",
        {"layout.json": Path(__file__).with_name("layout.json.jinja").read_text()},
    )
    description = json.loads(cubin.with_name("layout.json").read_text())
    for path in args.trace:
        with np.load(path) as archive:
            trace = dict(archive)
        inputs, cells = cases(trace, description["layout"])
        actual = evaluate(cubin, inputs, cells, description)
        print(json.dumps(dict(compare(trace, actual), trace=str(path))), flush=True)


if __name__ == "__main__":
    main()
