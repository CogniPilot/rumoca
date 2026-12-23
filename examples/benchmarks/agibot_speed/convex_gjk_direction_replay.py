"""Compare Modelica GJK search directions with separately compiled Warp CUDA."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import ctypes as ct
import json
from math import ceil
from pathlib import Path

import numpy as np
import warp as wp
from warp._src import build, context

from convex_simplex_replay import CAPSULE_MESH
from convex_support_warp import BLOCK, GJK_SUPPORT, SM, reference_entries
from cuda_replay import Kernel, dimensions
from reference import check_gpu_versions


ENTRY = "replay_direction"
REPLAY = r"""
extern "C" __global__ void replay_direction(
    const wp::vec3* closest, const float* distance, const wp::mat_t<4, 3, float>* simplex,
    const int* count, const bool* discrete_geometries, int extent, float* result)
{
    const int i = blockDim.x * blockIdx.x + threadIdx.x;
    if (i >= extent) return;
    float* values = result + 6 * i;
    REPLAY_BODY
}
"""
REFERENCE_INPUTS = """
    const auto var_x_k = closest[i];
    const float var_x_norm = distance[i];
    const auto var_simplex = simplex[i];
    const int var_n = count[i];
    const bool var_is_discrete = discrete_geometries[i];
"""
REFERENCE_OUTPUTS = """
    for (int j = 0; j < 3; ++j) {
        values[j] = var_56[j];
        values[j + 3] = var_57[j];
    }
"""
GENERATED_BODY = """
    const int64_t n = count[i];
    RMC_SUPPORT_EVAL_CHECKED(RMC_SUPPORT_GJK_DIRECTION, values, RMC_SUPPORT_GJK_DIRECTION_PREDICATES,
        closest[i].c, distance + i, &simplex[i].data[0][0], &n, discrete_geometries + i);
"""


def compile_operator(path, source, generated):
    match, = GJK_SUPPORT.finditer(source)
    if generated:
        body = GENERATED_BODY
    else:
        # Read the two computed results immediately before Warp evaluates the support points.
        direction, separator, _ = match[0][len(match[1]):].partition("    // sp1 = support")
        if not separator or "var_56 = wp::where(" not in direction or "var_57 = wp::where(" not in direction:
            raise RuntimeError("Expected the pinned Warp GJK search direction")
        body = REFERENCE_INPUTS + direction + REFERENCE_OUTPUTS
    path.write_text(source[:match.start()] + REPLAY.replace("REPLAY_BODY", body))
    binary = path.with_suffix(".cubin")
    build.build_cuda(str(path), SM, str(binary), pch_dir=context.runtime.get_nvrtc_pch_dir())
    return binary


def samples():
    rng = np.random.default_rng(43)
    cases = np.arange(4096)
    scales = np.array([1e-6, 1e-5, 1e-3, 0.1], dtype=np.float32)[cases // 8 % 4]
    closest = (rng.normal(size=(len(cases), 3)) * scales[:, None]).astype(np.float32)
    simplex = rng.uniform(-0.3, 0.3, (len(cases), 4, 3)).astype(np.float32)
    count = cases.astype(np.int32) % 4 + 1
    discrete = cases // 4 % 2 == 1
    # Segment-aligned directions, both face orientations, a degenerate plane, and the tuning threshold.
    closest[[5, 13]] = [1e-6, 0, 0]
    simplex[5, :2] = [[0, 0, 0], [1, 0, 0]]
    simplex[13, :2] = 0
    closest[[6, 14, 22, 30]] = [[0, 0, 1e-6], [0, 0, -1e-6], [0, 0, 1e-6], [0, 0, 1e-4]]
    simplex[[6, 14, 30], :3] = [[0, 0, 0], [1, 0, 0], [0, 1, 0]]
    simplex[22, :3] = [[0, 0, 0], [1, 0, 0], [2, 0, 0]]
    norm = np.linalg.norm(closest.astype(np.float64), axis=1).astype(np.float32)
    return closest, norm, simplex, count, discrete


def evaluate(binary, inputs):
    kernel = Kernel(binary, ENTRY)
    try:
        extent = inputs[0].shape[0]
        result = wp.empty((extent, 6), dtype=wp.float32)
        args = [*(ct.c_uint64(array.ptr) for array in inputs), ct.c_int(extent), ct.c_uint64(result.ptr)]
        kernel.launch(dimensions(ceil(extent / BLOCK), BLOCK), args)
        return result.numpy()
    finally:
        kernel.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("generated", type=Path, help="CUDA source directory from the --gjk-direction replay")
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    wp.init()
    report = json.loads(args.deployment.read_text())
    sources = reference_entries(report, args.deployment.parent / "warp-cache")
    reference = sources[CAPSULE_MESH].read_text()
    generated = (args.generated / (CAPSULE_MESH + ".cu")).read_text()
    if "#define RMC_SUPPORT_GJK_DIRECTION " not in generated:
        parser.error("Expected CUDA source generated with --gjk-direction")
    args.output.mkdir()
    with ThreadPoolExecutor(max_workers=2) as pool:
        stock = pool.submit(compile_operator, args.output / "warp.cu", reference, False)
        modelica = pool.submit(compile_operator, args.output / "rumoca.cu", generated, True)
        stock_binary, modelica_binary = stock.result(), modelica.result()
    cases = samples()
    with wp.ScopedDevice("cuda:0"):
        inputs = [wp.array(array) for array in cases]
        expected = evaluate(stock_binary, inputs)
        actual = evaluate(modelica_binary, inputs)
    differing = (expected.view(np.uint32) != actual.view(np.uint32)).any(axis=1)
    evidence = {
        "samples": len(differing),
        "mismatches": int(differing.sum()),
        "first_mismatch": int(np.flatnonzero(differing)[0]) if differing.any() else None,
    }
    (args.output / "comparison.json").write_text(json.dumps(evidence, indent=2) + "\n")
    print(json.dumps(evidence), flush=True)
    np.testing.assert_array_equal(expected.view(np.uint32), actual.view(np.uint32))


if __name__ == "__main__":
    main()
