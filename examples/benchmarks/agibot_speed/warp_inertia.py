"""Record both 61-DOF inertia solves in each SONIC 089 reference step."""

import argparse
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import smooth
import numpy as np
import warp as wp

from reference import STEPS, check_gpu_versions, gpu_data, load, start_state


def capture(model, initial, worlds):
    with wp.ScopedDevice("cuda:0"):
        gpu_model, data = gpu_data(model, initial, worlds)
        tile, = gpu_model.M_tiles
        if (tile.size, tile.adr.size, data.M.shape[1]) != (61, 1, 654):
            raise RuntimeError("Expected one indexed 61-by-61 inertia tile per world")
        indices = tile.elemid.numpy().reshape(tile.size, tile.size)
        if tile.adr.numpy().tolist() != [0] or np.max(indices) != 654 or np.min(indices) != 0:
            raise RuntimeError("Unexpected packed mass matrix gather")
        trace = []
        original = smooth.factor_solve_i

        def record(m, d, matrix, factor, diagonal, output, rhs, store_factor=True):
            # Read from the same live buffers the deployed kernel consumes.
            before = matrix[0:1].numpy()[0]
            force = rhs[0:1].numpy()[0]
            original(m, d, matrix, factor, diagonal, output, rhs, store_factor=store_factor)
            trace.append((before, force, output[0:1].numpy()[0], matrix is d.M))

        with patch.object(smooth, "factor_solve_i", record):
            for _ in range(STEPS):
                mjw.step(gpu_model, data)
    mass, rhs, solution, smooth_pass = map(np.stack, zip(*trace))
    if smooth_pass.tolist() != [True, False] * STEPS:
        raise RuntimeError("Expected the smooth and damping-adjusted solves in each Euler step")
    return {
        "tile_indices": indices,
        "packed_mass": mass.reshape(STEPS, 2, -1),
        "rhs": rhs.reshape(STEPS, 2, -1),
        "solution": solution.reshape(STEPS, 2, -1),
    }


def residual(trace):
    # The tile uses one-past-end gather indices for structural zeros.
    padded = np.pad(trace["packed_mass"], ((0, 0), (0, 0), (0, 1)))
    matrix = padded[..., trace["tile_indices"]]
    upper = np.triu(matrix.astype(np.float64))
    matrix = upper + np.swapaxes(np.triu(upper, k=1), -1, -2)
    x = trace["solution"].astype(np.float64)[..., None]
    b = trace["rhs"].astype(np.float64)[..., None]
    absolute = np.linalg.norm(matrix @ x - b, axis=(-1, -2))
    scale = np.linalg.norm(matrix, axis=(-1, -2)) * np.linalg.norm(x, axis=(-1, -2))
    scale += np.linalg.norm(b, axis=(-1, -2))
    return float(np.max(absolute / scale))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("scene", choices=("free", "collision"))
    parser.add_argument("output", type=Path)
    parser.add_argument("--worlds", default=1024, type=int)
    args = parser.parse_args()
    if args.worlds < 1:
        parser.error("--worlds must be positive")
    check_gpu_versions()
    model = load(args.xml.resolve())
    trace = capture(model, start_state(model, args.scene), args.worlds)
    error = residual(trace)
    if not np.isfinite(error) or error > 1e-6:
        raise RuntimeError(f"Captured inertia solve has relative residual {error}")
    with args.output.open("xb") as archive:
        np.savez_compressed(archive, **trace)
    print(json.dumps({
        "worlds": args.worlds, "sampled_world": 0, "steps": STEPS,
        "tile_width": 61, "passes": ["smooth", "damping_adjusted"],
        "max_relative_residual": error,
    }))


if __name__ == "__main__":
    main()
