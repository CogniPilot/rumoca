"""Compare rigid EPA witnesses on identical polytopes in separate CUDA binaries."""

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
from convex_support_warp import BLOCK, EPA_WITNESS, SM, reference_entries
from cuda_replay import Kernel, dimensions
from reference import check_gpu_versions

ENTRY = "replay_epa_witness"
REPLAY = r"""
extern "C" __global__ void replay_epa_witness(const wp::vec3* cases, int count, float* output)
{
    const int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i >= count) return;
    const wp::vec3* sample = cases + 13 * i;
    wp::vec3 vertices[12];
    for (int v = 0; v < 12; ++v) vertices[v] = sample[v];

    int faces[2] = {0 | (1 << 10) | (2 << 20), 3 | (4 << 10) | (5 << 20)};
    if (i % 4 == 2) faces[1] |= static_cast<int>(0x80000000u);
    wp::vec3 projection[2] = {sample[12], wp::vec3()};
    float squared[2] = {wp::dot(projection[0], projection[0]), 0.0f};
    int vertex_indices[12] = {};
    POLYTOPE polytope = {};
    polytope.vert = wp::array_t<wp::vec3>(vertices, 12);
    polytope.vert_index = wp::array_t<int>(vertex_indices, 12);
    polytope.face = wp::array_t<int>(faces, 2);
    polytope.face_pr = wp::array_t<wp::vec3>(projection, 2);
    polytope.face_norm2 = wp::array_t<float>(squared, 2);
    polytope.nvert = 6;
    polytope.nface = 2;
    GEOM left = {}, right = {};
    wp::vec3 first, second;
    float distance;
    WITNESS(polytope, left, right, 3, 7, 0, first, second, distance);
    for (int axis = 0; axis < 3; ++axis) {
        output[7 * i + axis] = first[axis];
        output[7 * i + axis + 3] = second[axis];
    }
    output[7 * i + 6] = distance;
}
"""


def compile_replay(path, source):
    match, = EPA_WITNESS.finditer(source)
    body = REPLAY.replace("POLYTOPE", match["polytope"]).replace("GEOM", match["geom"]).replace("WITNESS", match["entry"])
    path.write_text(source[:match.end()] + body)
    binary = path.with_suffix(".cubin")
    build.build_cuda(str(path), SM, str(binary), pch_dir=context.runtime.get_nvrtc_pch_dir())
    return binary


def samples():
    count = 1024
    sample = np.zeros((count, 13, 3), dtype=np.float32)
    triangle = np.array([[-1, -1, 1], [1, -1, 1], [0, 1, 1]], dtype=np.float32)
    rng = np.random.default_rng(832)
    for i, item in enumerate(sample):
        early = triangle.copy()
        if i % 4 != 0:
            early[:, 0] += 2
        alternate = triangle.copy()
        if i % 4 == 3:
            alternate[:, 2] = -1
        # Different world-space anchors make an alternate face visible in the returned witness.
        anchors = rng.integers(-16, 17, (6, 3)).astype(np.float32) / 64
        geometry = np.concatenate((early, alternate))
        direction = np.array([0, 0, 1])
        if i >= count // 2:
            angle = rng.uniform(-1.3, 1.3)
            cosine, sine = np.cos(angle), np.sin(angle)
            rotation = np.array([[cosine, 0, -sine], [0, 1, 0], [sine, 0, cosine]])
            geometry[:, :2] *= rng.uniform(0.7, 1.4, (1, 2))
            depth = rng.uniform(0.02, 2)
            geometry[:, 2] *= depth
            geometry = geometry @ rotation
            direction = depth * rotation[2]
        item[0:12:2] = geometry + anchors
        item[1:12:2] = anchors
        item[12] = direction
    # Dyadic analytic case: the first triangle misses the ray and the alternate has a fixed anchor.
    sample[1, 0:6:2] = triangle + [2, 0, 0]
    sample[1, 1:6:2] = 0
    sample[1, 6:12:2] = triangle + [1, 0, 0]
    sample[1, 7:12:2] = [1, 0, 0]
    return sample


def evaluate(binary, inputs):
    entry = Kernel(binary, ENTRY)
    try:
        count = inputs.shape[0]
        result = wp.empty((count, 7), dtype=wp.float32)
        args = [ct.c_uint64(inputs.ptr), ct.c_int(count), ct.c_uint64(result.ptr)]
        entry.launch(dimensions(ceil(count / BLOCK), BLOCK), args)
        return result.numpy()
    finally:
        entry.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("generated", type=Path, help="CUDA source directory from the --epa-witness replay")
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    wp.init()
    report = json.loads(args.deployment.read_text())
    sources = reference_entries(report, args.deployment.parent / "warp-cache")
    reference = sources[CAPSULE_MESH].read_text()
    generated = (args.generated / (CAPSULE_MESH + ".cu")).read_text()
    if "#define RMC_SUPPORT_EPA_WITNESS_RESULT " not in generated:
        parser.error("Expected CUDA source generated with --epa-witness")
    args.output.mkdir()
    with ThreadPoolExecutor(max_workers=2) as pool:
        stock = pool.submit(compile_replay, args.output / "warp.cu", reference)
        replacement = pool.submit(compile_replay, args.output / "rumoca.cu", generated)
        stock, replacement = stock.result(), replacement.result()
    with wp.ScopedDevice("cuda:0"):
        data = wp.array(samples(), dtype=wp.vec3)
        expected = evaluate(stock, data)
        actual = evaluate(replacement, data)
    np.testing.assert_array_equal(expected[1], [1, 0, 1, 1, 0, 0, -1])
    different = (expected.view(np.uint32) != actual.view(np.uint32)).any(axis=1)
    print(json.dumps({"cases": len(different), "mismatches": int(different.sum())}), flush=True)
    np.testing.assert_array_equal(actual.view(np.uint32), expected.view(np.uint32))


if __name__ == "__main__":
    main()
