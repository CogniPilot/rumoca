"""Replay the cuSolverDx inertia tile separately from the MuJoCo physics graph."""

import argparse
import json
from pathlib import Path

import numpy as np
import warp as wp

from reference import check_gpu_versions

TILE_WIDTH = 61
TILE_CELLS = TILE_WIDTH * TILE_WIDTH
BLOCK_THREADS = 32


# Adapts the shared tile operations in MuJoCo Warp 4.1.0,
# mujoco_warp/_src/smooth.py::_tile_cholesky_factorize_solve_block.
# Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
@wp.kernel(enable_backward=False)
def inertia_tile(
    gather: wp.array[int],
    mass: wp.array2d[float],
    rhs: wp.array2d[float],
    output: wp.array2d[float],
):
    world, _ = wp.tid()
    offsets = wp.tile_load(gather, shape=(TILE_CELLS,), storage="shared")
    dense = wp.tile_load_indexed(mass[world], offsets, shape=(TILE_CELLS,), storage="shared")
    upper = wp.tile_reshape(dense, (TILE_WIDTH, TILE_WIDTH))
    wp.tile_cholesky_inplace(upper, fill_mode="upper")
    force = wp.tile_load(rhs[world], shape=(TILE_WIDTH,))
    solution = wp.tile_cholesky_solve(upper, force, fill_mode="upper")
    wp.tile_store(output[world], solution)


def replay(path, worlds):
    with np.load(path) as archive:
        tile_indices = archive["tile_indices"]
        mass = archive["packed_mass"].reshape(-1, 654)
        rhs = archive["rhs"].reshape(-1, TILE_WIDTH)
        expected = archive["solution"].reshape(-1, TILE_WIDTH)
    cases = np.arange(worlds) % len(mass)
    gather = wp.array(tile_indices.flatten(), dtype=wp.int32)
    packed = wp.array(mass[cases], dtype=wp.float32)
    force = wp.array(rhs[cases], dtype=wp.float32)
    output = wp.empty((worlds, TILE_WIDTH), dtype=wp.float32)
    wp.launch_tiled(
        inertia_tile, dim=(worlds, 1), inputs=[gather, packed, force],
        outputs=[output], block_dim=BLOCK_THREADS,
    )
    actual = output.numpy()
    np.testing.assert_array_equal(actual.view(np.uint32), expected[cases].view(np.uint32))
    return {
        "trace": str(path),
        "worlds": worlds,
        "block_threads": BLOCK_THREADS,
        "tile_width": TILE_WIDTH,
        "bit_exact_scalars": actual.size,
        "distinct_systems": min(len(mass), worlds),
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("trace", type=Path, nargs="+")
    parser.add_argument("--worlds", type=int, default=1024)
    args = parser.parse_args()
    if args.worlds < 1:
        parser.error("--worlds must be positive")
    check_gpu_versions()
    with wp.ScopedDevice("cuda:0"):
        for path in args.trace:
            print(json.dumps(replay(path, args.worlds)), flush=True)


if __name__ == "__main__":
    main()
