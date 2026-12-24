"""Compare EPA initialization and GJK face seeds on identical simplex inputs."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import ctypes as ct
import json
from math import ceil
from pathlib import Path
import re

import numpy as np
import warp as wp
from warp._src import build, context

from convex_simplex_replay import CAPSULE_MESH
from convex_support_warp import (BLOCK, EPA_SEGMENT_SEED, EPA_SIMPLEX_FACE, EPA_TETRA_SEED,
                                 EPA_TRIANGLE_SEED, SM, reference_entries)
from cuda_replay import Kernel, dimensions
from reference import check_gpu_versions

ENTRIES = {2: ("replay_epa_segment", 146), 3: ("replay_epa_triangle", 146), 4: ("replay_epa_tetrahedron", 128)}


def compile_replay(source, path):
    tetra, = EPA_TETRA_SEED.finditer(source)
    segment, = EPA_SEGMENT_SEED.finditer(source)
    triangle, = EPA_TRIANGLE_SEED.finditer(source)
    simplex, = EPA_SIMPLEX_FACE.finditer(source)
    symbols = {
        "POLYTOPE": re.search(r"\b(Polytope_\w+) var_pt", tetra[1])[1],
        "GJK_RESULT": re.search(r"\b(GJKResult_\w+) var_result", simplex[1])[1],
        "TETRA_SEED": re.search(r"\b(_polytope4_\d+)\(", tetra[1])[1],
        "SEGMENT_SEED": re.search(r"\b(_polytope2_\d+)\(", segment[1])[1],
        "TRIANGLE_SEED": re.search(r"\b(_polytope3_\d+)\(", triangle[1])[1],
        "GEOM": re.search(r"\b(Geom_\w+) var_geom1", segment[1])[1],
        "SIMPLEX_FACE": re.search(r"\b(_gjk_simplex_to_epa_\d+)\(", simplex[1])[1],
    }
    replay = Path(__file__).with_suffix(".cuh").read_text()
    for name, symbol in symbols.items():
        replay = replay.replace(name, symbol)
    path.write_text(source[:simplex.end()] + "\n" + replay)
    cubin = path.with_suffix(".cubin")
    build.build_cuda(str(path), SM, str(cubin), pch_dir=context.runtime.get_nvrtc_pch_dir())
    return cubin


def samples(dimension):
    rng = np.random.default_rng(127)
    regular = np.array([[1, 1, 1], [1, -1, -1], [-1, 1, -1], [-1, -1, 1]])
    outside = regular + [0, 4, 0]
    boundary = np.array([[1, 1, 0], [-1, 0, 0], [0, -1, 0], [0, 0, 1]])
    coplanar = boundary.copy()
    coplanar[3] = coplanar[2]
    templates = np.array([regular, outside, boundary, coplanar])
    if dimension == 3:
        templates[3, 2] = templates[3, 1]
    data = np.zeros((1024, 4, 3), dtype=np.float32)
    for i, item in enumerate(data):
        shape = templates[i // 4 % len(templates)]
        if i // 16 % 2 == 0:
            item[:] = shape
            continue
        rotation, _ = np.linalg.qr(rng.normal(size=(3, 3)))
        item[:] = rng.uniform(0.08, 4) * (shape @ rotation)
    if dimension == 2:
        data[0, :2] = [[0, 0, 0], [1, 0, 0]]
    if dimension == 3:
        data[:2, :3] = boundary[:3]
    return data


def evaluate(binary, inputs, dimension):
    entry, words = ENTRIES[dimension]
    kernel = Kernel(binary, entry)
    try:
        count = inputs.shape[0]
        output = wp.empty((count, words), dtype=wp.uint32)
        args = [ct.c_uint64(inputs.ptr), ct.c_int(count), ct.c_uint64(output.ptr)]
        kernel.launch(dimensions(ceil(count / BLOCK), BLOCK), args)
        return output.numpy()
    finally:
        kernel.close()


def compare_seed(stock, replacement, dimension, output):
    inputs = wp.array(samples(dimension), dtype=wp.vec3)
    expected = evaluate(stock, inputs, dimension)
    actual = evaluate(replacement, inputs, dimension)
    statuses, counts = np.unique(expected[:, 0].view(np.int32), return_counts=True)
    mismatches = int(np.count_nonzero(np.any(actual != expected, axis=1)))
    print(json.dumps(dict(dimension=dimension, cases=len(expected),
                          statuses=dict(zip(statuses.tolist(), counts.tolist())), mismatches=mismatches)), flush=True)
    np.savez(output / f"comparison-{dimension}.npz", expected=expected, actual=actual)
    return statuses, mismatches


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("generated", type=Path, help="CUDA sources built with --epa-seed")
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    wp.init()
    report = json.loads(args.deployment.read_text())
    reference = reference_entries(report, args.deployment.parent / "warp-cache")[CAPSULE_MESH].read_text()
    generated = (args.generated / (CAPSULE_MESH + ".cu")).read_text()
    if "#define RMC_SUPPORT_EPA_TETRA_STATUS " not in generated:
        parser.error("Expected CUDA source generated with --epa-seed")
    args.output.mkdir()
    with ThreadPoolExecutor(max_workers=2) as pool:
        stock = pool.submit(compile_replay, reference, args.output / "warp.cu")
        replacement = pool.submit(compile_replay, generated, args.output / "rumoca.cu")
        stock, replacement = stock.result(), replacement.result()
    with wp.ScopedDevice("cuda:0"):
        results = {dimension: compare_seed(stock, replacement, dimension, args.output) for dimension in (2, 3, 4)}
    assert {-1, 0, 1} <= set(results[2][0])
    assert {0, 2, 3, 4, 5, 8} <= set(results[3][0])
    assert set(results[4][0]) == {-1, 0, 12}
    if any(mismatches for _, mismatches in results.values()):
        raise SystemExit("EPA initialization disagrees with the pinned Warp equations")


if __name__ == "__main__":
    main()
