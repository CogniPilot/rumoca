"""Compare manifold selection, polygon clipping, and reduction with captured Warp CUDA."""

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

from convex_support_warp import (
    BLOCK, BOX_MESH_ENTRY, FACE_RECOVERY, MANIFOLD_FEATURE, MANIFOLD_NORMALS, POLYGON_CLIP, SM, reference_entries,
)
from cuda_replay import Kernel, dimensions
from reference import check_gpu_versions

ENTRY = "replay_polygon_clip"
CLIP_WIDTH = 157
FEATURE_WIDTH = CLIP_WIDTH + 19
FACE_WIDTH = FEATURE_WIDTH + 26
MARGIN_WIDTH = FACE_WIDTH + 28
NORMAL_PROBES = Path(__file__).with_name("convex_manifold_normal_replay.cuh").read_text()
NORMAL_WIDTH = MARGIN_WIDTH + 85
WIDTH = NORMAL_WIDTH + 7
BOX_EDGE_STANDALONE_FOLDS = ("0, 7, 7", "0, 0, 0", "0, 0, 4", "7, 0, 1", "0, 7, 0")
REFERENCE_MARGINS = r"""
static CUDA_CALLABLE void reference_margins(
    int count, wp::mat_t<4, 3, float>& first, wp::mat_t<4, 3, float>& second, wp::vec4& distances,
    wp::vec3 normal, float margin1, float margin2, float total)
{
    if (margin1 != 0.0f || margin2 != 0.0f) {
        for (int k = 0; k < count; ++k) {
            if (margin1 != 0.0f) first.set_row(k, wp::add(wp::extract(first, k), wp::mul(margin1, normal)));
            if (margin2 != 0.0f) second.set_row(k, wp::sub(wp::extract(second, k), wp::mul(margin2, normal)));
            distances[k] -= total;
        }
    }
}
"""
REPLAY = r"""
extern "C" __global__ void replay_polygon_clip(
    const wp::vec3* samples, const int* sizes, const float* margins, int count, float* output)
{
    const int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i >= count) return;
    const wp::vec3* sample = samples + 18 * i;
    wp::vec3 face1[8], face2[8];
    for (int j = 0; j < 8; ++j) {
        face1[j] = sample[j];
        face2[j] = sample[j + 8];
    }
    wp::vec3 normals[8] = {};
    float offsets[8] = {};
    wp::vec3 polygon[16] = {}, clipped[16] = {};
    wp::mat_t<4, 3, float> first, second;
    wp::vec4 distances;
    int points;
    CLIP(wp::array_t<wp::vec3>(normals, 8), wp::array_t<float>(offsets, 8),
         wp::array_t<wp::vec3>(face1, 8), sizes[2 * i],
         wp::array_t<wp::vec3>(face2, 8), sizes[2 * i + 1],
         sample[16], sample[17], margins[i],
         wp::array_t<wp::vec3>(polygon, 16), wp::array_t<wp::vec3>(clipped, 16),
         points, first, second, distances);
    float* result = output + WIDTH * i;
    *result++ = points;
    for (int p = 0; p < 4; ++p) {
        for (int k = 0; k < 3; ++k) *result++ = first.data[p][k];
        for (int k = 0; k < 3; ++k) *result++ = second.data[p][k];
        *result++ = distances[p];
    }
    for (int p = 0; p < 8; ++p) {
        for (int k = 0; k < 3; ++k) *result++ = normals[p][k];
        *result++ = offsets[p];
    }
    for (int p = 0; p < 16; ++p) {
        for (int k = 0; k < 3; ++k) *result++ = polygon[p][k];
        for (int k = 0; k < 3; ++k) *result++ = clipped[p][k];
    }
    int source_indices[6] = {17, 1, 29, 2, 41, 3};
    if (i & 1) source_indices[2] = source_indices[0];
    if (i & 2) source_indices[4] = source_indices[0];
    if (i & 4) source_indices[4] = source_indices[2];
    wp::vec_t<3, int> vertex_ids;
    wp::mat_t<3, 3, float> vertex_positions;
    wp::vec3 vertices[6];
    for (int j = 0; j < 6; ++j) vertices[j] = sample[j];
    int dimension;
    FEATURE_DIM(wp::vec_t<3, int>(0, 1, 2), wp::array_t<int>(source_indices, 6),
                wp::array_t<wp::vec3>(vertices, 6), i >= count / 2, dimension, vertex_ids, vertex_positions);
    *result++ = dimension;
    for (int j = 0; j < 3; ++j) {
        *result++ = vertex_ids[j];
        for (int k = 0; k < 3; ++k) *result++ = vertex_positions.data[j][k];
    }
    wp::vec3 direction = sample[16];
    wp::vec3 first_normals[3] = {sample[17], sample[0], sample[17]};
    wp::vec3 second_normals[3] = {sample[1], sample[2], sample[16]};
    // Probe the face threshold from both sides, including equal scores.
    second_normals[2] = wp::mul(second_normals[2], 0.9960509968448313f + (i % 5 - 2) * 6e-8f);
    const auto first_faces = wp::array_t<wp::vec3>(first_normals, 3);
    const auto second_faces = wp::array_t<wp::vec3>(second_normals, 3);
    int found;
    wp::vec_t<2, int> pair;
    ALIGNED_FACES(first_faces, 3, second_faces, i % 9 == 8 ? 0 : 3, direction, found, pair);
    *result++ = found;
    *result++ = pair[0];
    *result++ = pair[1];
    wp::vec3 edges[2] = {wp::vec3(0, 0.99605f, 0.088782947f + (i % 5 - 2) * 6e-9f),
                         wp::vec3(0, 1, 0)};
    wp::vec3 edge_normals[2] = {sample[17], sample[16]};
    ALIGNED_EDGE(wp::array_t<wp::vec3>(edges, 2), i % 9 == 8 ? 0 : 2, wp::array_t<wp::vec3>(edge_normals, 2), 2,
                 direction, 1e-10f, found, pair);
    *result++ = found;
    *result++ = pair[0];
    *result++ = pair[1];
    wp::mat_t<3, 3, float> rotation;
    for (int k = 0; k < 3; ++k) {
        for (int j = 0; j < 3; ++j) {
            rotation.data[k][j] = i < 2 ? static_cast<float>(j == k) : sample[k + 8][j] + sample[k + 3][j] * 0.21f;
        }
    }
    wp::vec3 extent = i < 2 ? wp::vec3(0.5f, 0.25f, 0.125f)
                             : wp::vec3(0.03713f, 0.08227f, 0.01574f);
    wp::vec3 box[4] = {};
    const auto box_array = wp::array_t<wp::vec3>(box, 4);
    *result++ = BOX_FACE(rotation, sample[3], extent, i % 8 - 1, box_array);
    for (int p = 0; p < 4; ++p) {
        for (int k = 0; k < 3; ++k) *result++ = box[p][k];
    }
    wp::vec3 mesh[4] = {};
    int polygon_starts[3] = {0, 0, 3};
    int polygon_sizes[3] = {0, 3, 4};
    int polygon_vertices[7] = {2, 3, 0, 0, 1, 3, 2};
    *result++ = MESH_FACE(rotation, sample[3], 1, 1, wp::array_t<wp::vec3>(vertices, 6),
                          wp::array_t<int>(polygon_starts, 3), wp::array_t<int>(polygon_sizes, 3),
                          wp::array_t<int>(polygon_vertices, 7), i & 1, wp::array_t<wp::vec3>(mesh, 4));
    for (int p = 0; p < 4; ++p) {
        for (int k = 0; k < 3; ++k) *result++ = mesh[p][k];
    }
    for (int p = 0; p < 4; ++p) {
        first.set_row(p, sample[p]);
        second.set_row(p, sample[p + 8]);
        distances[p] = margins[i] - 0.1f;
    }
    float margin1 = i & 1 ? (i % 11 + 1) * 0.013f : 0.0f;
    float margin2 = i & 2 ? (i % 7 + 1) * 0.009f : 0.0f;
    ADJUST_MARGINS(i % 5, first, second, distances, sample[16], margin1, margin2, margin1 + margin2);
    for (int p = 0; p < 4; ++p) {
        for (int k = 0; k < 3; ++k) *result++ = first.data[p][k];
        for (int k = 0; k < 3; ++k) *result++ = second.data[p][k];
        *result++ = distances[p];
    }
    replay_candidate_normals(rotation, sample[3], extent, sample, i, result);
    replay_manifold_plan(i, output + WIDTH * i + NORMAL_WIDTH);
}
"""


def compile_replay(path, source):
    match, = POLYGON_CLIP.finditer(source)
    function = re.search(r"\b(_polygon_clip_\d+)\(", match[1])[1]
    body = NORMAL_PROBES + REPLAY.replace("CLIP", function).replace("NORMAL_WIDTH", str(NORMAL_WIDTH)).replace(
        "WIDTH", str(WIDTH)
    )
    callbacks = [
        (MANIFOLD_FEATURE, {"_feature_dim": "FEATURE_DIM", "_aligned_faces": "ALIGNED_FACES",
                            "_aligned_face_edge": "ALIGNED_EDGE"}),
        (FACE_RECOVERY, {"_box_face": "BOX_FACE", "_mesh_face": "MESH_FACE"}),
        (MANIFOLD_NORMALS, {
            "_box_normals": "PROBE_BOX_NORMALS", "_box_normals2": "PROBE_BOX_FALLBACK",
            "_mesh_normals": "PROBE_MESH_NORMALS", "_box_edge_normals": "PROBE_BOX_EDGES",
            "_mesh_edge_normals": "PROBE_MESH_EDGES", "_capsule_edge_normals": "PROBE_CAPSULE_EDGE",
        }),
    ]
    for pattern, names in callbacks:
        for callback in pattern.finditer(source, 0, match.start()):
            entry = re.search(r"\b(" + callback["entry"] + r"_\d+)\(", callback[1])[1]
            body = body.replace(names[callback["entry"]], entry)
    prefix = source[:match.end()]
    if "generated_box_edge_rotation(var_mat," in prefix:
        # NVRTC shares different products when this probe calls the Warp
        # callback directly. The live replay checks the deployment masks.
        orders = iter(BOX_EDGE_STANDALONE_FOLDS)
        prefix, replacements = re.subn(
            r"generated_box_edge_rotation\(var_mat, (var_\d+), \d+, \d+, \d+\)",
            lambda op: f"generated_box_edge_rotation(var_mat, {op[1]}, {next(orders)})", prefix,
        )
        if replacements != len(BOX_EDGE_STANDALONE_FOLDS):
            raise RuntimeError("Expected all five box edge transforms in the standalone replay")
    elif "generated_box_edge_candidates(var_dim," in prefix:
        prefix, replacements = re.subn(r"(ret_0, ret_1, )BoxEdgeRounding::box_mesh\)", r"\1BoxEdgeRounding::standalone)", prefix)
        if replacements != 1:
            raise RuntimeError("Expected one box edge candidate traversal in the standalone replay")
    margins = "generated_manifold_margins" if "generated_manifold_margins(" in prefix else "reference_margins"
    path.write_text(prefix + REFERENCE_MARGINS + body.replace("ADJUST_MARGINS", margins))
    binary = path.with_suffix(".cubin")
    build.build_cuda(str(path), SM, str(binary), pch_dir=context.runtime.get_nvrtc_pch_dir())
    return binary


def samples():
    count = 1024
    rng = np.random.default_rng(966)
    data = np.zeros((count, 18, 3), dtype=np.float32)
    sizes = np.full((count, 2), 4, dtype=np.int32)
    margins = np.zeros(count, dtype=np.float32)
    square = np.array([[-1, -1, 0], [-1, 1, 0], [1, 1, 0], [1, -1, 0]], dtype=np.float32)
    angles = np.arange(8) * (-np.pi / 4)
    octagon = np.column_stack((np.cos(angles), np.sin(angles)))
    for i, sample in enumerate(data):
        kind = i % 8
        sample[:4] = square
        sample[8:12] = 0.5 * square
        sample[8:16, 2] = -0.0625
        sample[16, 2] = 1
        sample[17, 2] = -1
        if kind in (1, 2):
            # An octagon contained by the square and one that crosses its edges.
            sizes[i, 1] = 8
            sample[8:16, :2] = (0.8 if kind == 1 else 1.1) * octagon
        elif kind == 3:
            sizes[i, 1] = 2
            sample[8:10, :2] = [[-2, -0.6], [2, 0.6]]
        elif kind == 4:
            sample[8:12, 0] += 3
        elif kind == 5:
            sample[8:12, 2] = [-0.04, 0.02, 0.06, -0.02]
            margins[i] = 0.03
        elif kind == 6:
            sizes[i, 0] = 2
        elif kind == 7:
            sizes[i, 1] = 2
            sample[8:10, :2] = [[-1, -0.75], [-1, 1.2]]
        if i >= count // 2:
            angle = rng.uniform(-1.2, 1.2)
            sine, cosine = np.sin(angle), np.cos(angle)
            rotation = np.array([[cosine, 0, -sine], [0, 1, 0], [sine, 0, cosine]])
            sample[:] = sample @ rotation
            sample[:16] += rng.uniform(-0.3, 0.3, 3)
    return data, sizes, margins


def evaluate(binary, inputs):
    kernel = Kernel(binary, ENTRY)
    try:
        count = inputs[0].shape[0]
        result = wp.empty((count, WIDTH), dtype=wp.float32)
        operands = [*(ct.c_uint64(array.ptr) for array in inputs), ct.c_int(count), ct.c_uint64(result.ptr)]
        kernel.launch(dimensions(ceil(count / BLOCK), BLOCK), operands)
        return result.numpy()
    finally:
        kernel.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("generated", type=Path, help="CUDA sources from the --manifold-clip replay")
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    wp.init()
    report = json.loads(args.deployment.read_text())
    sources = reference_entries(report, args.deployment.parent / "warp-cache")
    original = sources[BOX_MESH_ENTRY].read_text()
    generated = (args.generated / (BOX_MESH_ENTRY + ".cu")).read_text()
    if "#define RMC_CLIP_QUAD " not in generated:
        parser.error("Expected CUDA source generated with --manifold-clip")
    args.output.mkdir()
    with ThreadPoolExecutor(max_workers=2) as pool:
        stock = pool.submit(compile_replay, args.output / "warp.cu", original)
        candidate = pool.submit(compile_replay, args.output / "rumoca.cu", generated)
        stock_binary, candidate_binary = stock.result(), candidate.result()
    with wp.ScopedDevice("cuda:0"):
        points, sizes, margins = samples()
        inputs = (wp.array(points, dtype=wp.vec3), wp.array(sizes), wp.array(margins))
        expected = evaluate(stock_binary, inputs)
        actual = evaluate(candidate_binary, inputs)
    np.testing.assert_array_equal(expected[:5, 0], [4, 4, 4, 2, 0])
    np.testing.assert_array_equal(expected[0, [7, 14, 21, 28]], [-0.0625] * 4)
    np.testing.assert_array_equal(expected[:5, CLIP_WIDTH], [3, 2, 2, 1, 2])
    np.testing.assert_array_equal(expected[:5, CLIP_WIDTH + 13], [0, 0, 0, 1, 1])
    np.testing.assert_array_equal(expected[:5, CLIP_WIDTH + 17], [0, 0, 1, 1, 1])
    np.testing.assert_array_equal(expected[:8, FEATURE_WIDTH], [0, 4, 4, 4, 4, 4, 4, 0])
    np.testing.assert_array_equal(expected[1, FEATURE_WIDTH + 1:FEATURE_WIDTH + 4], [1.5, -0.75, 0.125])
    np.testing.assert_array_equal(expected[:2, FEATURE_WIDTH + 13], [3, 4])
    np.testing.assert_array_equal(expected[0, FEATURE_WIDTH + 14:FEATURE_WIDTH + 17], [0, 0, 0])
    np.testing.assert_array_equal(expected[0, NORMAL_WIDTH:], [2, 0, 1, 0, 0, 0.125, 0.125])
    differences = actual.view(np.uint32) != expected.view(np.uint32)
    evidence = {
        "cases": len(differences), "differences": int(differences.any(axis=1).sum()),
        "face_differences": int(differences[:, FEATURE_WIDTH:FACE_WIDTH].any(axis=1).sum()),
        "margin_differences": int(differences[:, FACE_WIDTH:MARGIN_WIDTH].any(axis=1).sum()),
        "normal_differences": int(differences[:, MARGIN_WIDTH:NORMAL_WIDTH].any(axis=1).sum()),
        "plan_differences": int(differences[:, NORMAL_WIDTH:].any(axis=1).sum()),
    }
    (args.output / "comparison.json").write_text(json.dumps(evidence) + "\n")
    print(json.dumps(evidence), flush=True)
    np.testing.assert_array_equal(actual.view(np.uint32), expected.view(np.uint32))


if __name__ == "__main__":
    main()
