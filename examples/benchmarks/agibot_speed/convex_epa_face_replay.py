"""Compare Modelica EPA face geometry with separately compiled Warp CUDA."""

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
from convex_support_warp import BLOCK, EPA_ATTACH_FACE, SM, reference_entries
from cuda_replay import Kernel, dimensions
from reference import check_gpu_versions


ENTRY = "replay_face"
REPLAY = r"""
extern "C" __global__ void replay_face(const wp::vec3* data, int extent, float* result)
{
    const int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i >= extent) return;
    const auto sample = data + 4 * i;
    float* values = result + 5 * i;
    REPLAY_BODY
}
"""
REFERENCE_BODY = """
    wp::vec3 vertices[6] = {sample[0], wp::vec3(), sample[1], wp::vec3(), sample[2], wp::vec3()};
    wp::vec3 projection[1] = {};
    float squared[1] = {};
    int face[1] = {-1};
    POLYTOPE pt = {};
    pt.center = sample[3];
    pt.vert = wp::array_t<wp::vec3>(vertices, 6);
    pt.face = wp::array_t<int>(face, 1);
    pt.face_pr = wp::array_t<wp::vec3>(projection, 1);
    pt.face_norm2 = wp::array_t<float>(squared, 1);
    values[3] = ATTACH(pt, 0, 0, 1, 2);
    for (int j = 0; j < 3; ++j) values[j] = projection[0][j];
    values[4] = face[0] >= 0;
"""
GENERATED_BODY = """
    RMC_SUPPORT_EVAL_CHECKED(RMC_SUPPORT_EPA_FACE, values, RMC_SUPPORT_EPA_FACE_PREDICATES,
                             sample[0].c, sample[1].c, sample[2].c, sample[3].c);
"""


def compile_operator(path, source, generated):
    match, = EPA_ATTACH_FACE.finditer(source)
    if generated:
        body = GENERATED_BODY
    else:
        function, polytope = re.search(r"(_attach_face_\d+)\(\n    (Polytope_\w+)", match[1]).groups()
        body = REFERENCE_BODY.replace("POLYTOPE", polytope).replace("ATTACH", function)
    path.write_text(source[:match.end()] + REPLAY.replace("REPLAY_BODY", body))
    binary = path.with_suffix(".cubin")
    build.build_cuda(str(path), SM, str(binary), pch_dir=context.runtime.get_nvrtc_pch_dir())
    return binary


def samples():
    rng = np.random.default_rng(124)
    inputs = rng.uniform(-0.5, 0.5, (4096, 4, 3)).astype(np.float32)
    # Repeated vertex, a plane through the origin, and both orientations of a near-degenerate face.
    inputs[0, 1] = inputs[0, 0]
    inputs[1, :3] = [[1, 0, 0], [0, 1, 0], [1, 1, 0]]
    inputs[2:4, :3] = [[0, 0, 1e-6], [1e-6, 0, 1e-6], [0, 1e-6, 1e-6]]
    inputs[2:4, 3] = [[0, 0, 0], [0, 0, 2e-6]]
    return inputs


def evaluate(binary, inputs):
    kernel = Kernel(binary, ENTRY)
    try:
        extent = inputs.shape[0]
        result = wp.empty((extent, 5), dtype=wp.float32)
        args = [ct.c_uint64(inputs.ptr), ct.c_int(extent), ct.c_uint64(result.ptr)]
        kernel.launch(dimensions(ceil(extent / BLOCK), BLOCK), args)
        return result.numpy()
    finally:
        kernel.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("generated", type=Path, help="CUDA source directory from the --epa-face replay")
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    wp.init()
    report = json.loads(args.deployment.read_text())
    sources = reference_entries(report, args.deployment.parent / "warp-cache")
    reference = sources[CAPSULE_MESH].read_text()
    generated = (args.generated / (CAPSULE_MESH + ".cu")).read_text()
    if "#define RMC_SUPPORT_EPA_FACE " not in generated:
        parser.error("Expected CUDA source generated with --epa-face")
    args.output.mkdir()
    with ThreadPoolExecutor(max_workers=2) as pool:
        stock = pool.submit(compile_operator, args.output / "warp.cu", reference, False)
        modelica = pool.submit(compile_operator, args.output / "rumoca.cu", generated, True)
        stock_binary, modelica_binary = stock.result(), modelica.result()
    with wp.ScopedDevice("cuda:0"):
        inputs = wp.array(samples())
        expected = evaluate(stock_binary, inputs)
        actual = evaluate(modelica_binary, inputs)
    differing = (expected.view(np.uint32) != actual.view(np.uint32)).any(axis=1)
    evidence = {"samples": len(differing), "mismatches": int(differing.sum())}
    (args.output / "comparison.json").write_text(json.dumps(evidence, indent=2) + "\n")
    print(json.dumps(evidence), flush=True)
    np.testing.assert_array_equal(expected.view(np.uint32), actual.view(np.uint32))


if __name__ == "__main__":
    main()
