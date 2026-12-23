"""Compare checked Modelica simplex operators with separately compiled Warp CUDA."""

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

from convex_support_warp import AFFINE, BLOCK, SM, SOURCE, reference_entries
from cuda_replay import Kernel, dimensions
from reference import check_gpu_versions


CAPSULE_MESH = "ccd_kernel_builder__locals__ccd_kernel_68590be8_cuda_kernel_forward"
GJK = re.compile(r"^static CUDA_CALLABLE GJKResult_\w+ gjk_0\(", re.MULTILINE)
SAMPLES = 1024
ENTRY = "replay_simplex"
REPLAY = r"""
extern "C" __global__ void replay_simplex(
    const wp::mat_t<4, 3, float>* vertices, const wp::vec_t<4, float>* weights,
    const int* counts, int extent, wp::vec_t<4, float>* simplex, wp::vec_t<3, float>* witness
#ifdef RMC_REPLAY_AFFINE
    , wp::vec_t<3, float>* affine
#endif
    )
{
    const int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i < extent) {
        simplex[i] = _subdistance_0(counts[i], vertices[i]);
        witness[i] = _linear_combine_0(counts[i], weights[i], vertices[i]);
#ifdef RMC_REPLAY_AFFINE
        affine[i] = _tri_affine_coord_0(wp::extract(vertices[i], 0), wp::extract(vertices[i], 1),
                                       wp::extract(vertices[i], 2), wp::extract(vertices[i], 3));
#endif
    }
}
"""


def compile_operator(path, source, affine=False):
    match, = GJK.finditer(source)
    code = source[:match.start()]
    if affine:
        replacement = re.search(r"^#define RMC_AFFINE_COORDINATES .+$", source, re.MULTILINE)
        if replacement:
            code += replacement[0] + "\n" + (SOURCE / "convex_affine_overlay.cuh").read_text()
        else:
            original, = AFFINE.finditer(source)
            code += original[0] + "\n"
        code += "\n#define RMC_REPLAY_AFFINE\n"
    path.write_text(code + REPLAY)
    binary = path.with_suffix(".cubin")
    build.build_cuda(str(path), SM, str(binary), pch_dir=context.runtime.get_nvrtc_pch_dir())
    return binary


def run(binary, inputs, affine=False):
    entry = Kernel(binary, ENTRY)
    try:
        samples = inputs[0].shape[0]
        outputs = [wp.zeros((samples, width), dtype=wp.float32) for width in (4, 3, 3)[:2 + affine]]
        args = [*(ct.c_uint64(array.ptr) for array in inputs), ct.c_int(samples),
                *(ct.c_uint64(array.ptr) for array in outputs)]
        entry.launch(dimensions(ceil(samples / BLOCK), BLOCK), args)
        return tuple(array.numpy() for array in outputs)
    finally:
        entry.close()


def compare(reference, candidate, vertices, weights, counts):
    report = {}
    for name, expected, actual in zip(("weights", "witness", "affine"), reference, candidate):
        report[name] = {}
        different = (expected.view(np.uint32) != actual.view(np.uint32)).any(axis=1)
        for count in np.unique(counts).tolist():
            selected = np.flatnonzero((counts == count) & different)
            report[name][count] = {"samples": int((counts == count).sum()), "mismatches": int(selected.size)}
            if selected.size:
                i = selected[0]
                report[name][count]["first"] = dict(
                    vertices=vertices[i].tolist(), weights=weights[i].tolist(),
                    reference=expected[i].tolist(), candidate=actual[i].tolist(),
                )
    return report


def load_witnesses(paths):
    cases = []
    for path in paths:
        original_count = len(cases)
        for line in path.read_text().splitlines():
            if not line.startswith('{"kernel":'):
                continue
            record = json.loads(line)
            if record.get("operation") in ("weights", "witness"):
                cases.append((record["simplex"], record["weights"], record["count"]))
            elif record.get("operation") == "affine":
                cases.append(([*record["vertices"], record["point"]], [0, 0, 0, 0], 3))
        if len(cases) == original_count:
            raise ValueError(f"No simplex audit witnesses in {path}")
    return cases


def samples(witnesses):
    rng = np.random.default_rng(73)
    vertices = rng.uniform(-0.2, 0.2, (SAMPLES, 4, 3)).astype(np.float32)
    weights = rng.uniform(0, 1, (SAMPLES, 4)).astype(np.float32)
    counts = np.arange(SAMPLES, dtype=np.int32) % 4 + 1
    if not witnesses:
        return vertices, weights, counts
    case_vertices, case_weights, case_counts = zip(*witnesses)
    return (
        np.concatenate((vertices, np.asarray(case_vertices, dtype=np.float32))),
        np.concatenate((weights, np.asarray(case_weights, dtype=np.float32))),
        np.concatenate((counts, np.asarray(case_counts, dtype=np.int32))),
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("generated", type=Path, help="CUDA source directory from the --simplex collision replay")
    parser.add_argument("output", type=Path)
    parser.add_argument("--witnesses", type=Path, action="append", default=[],
                        help="Append the simplex operands recorded by a collision audit log")
    parser.add_argument("--epa-affine", action="store_true", help="Also compare EPA affine coordinates")
    args = parser.parse_args()
    check_gpu_versions()
    wp.init()
    report = json.loads(args.deployment.read_text())
    sources = reference_entries(report, args.deployment.parent / "warp-cache")
    original = sources[CAPSULE_MESH].read_text()
    generated = (args.generated / (CAPSULE_MESH + ".cu")).read_text()
    if "#define RMC_SIMPLEX_WEIGHTS " not in generated or "#define RMC_SIMPLEX_WITNESS " not in generated:
        parser.error("Expected CUDA source generated with --simplex")
    if args.epa_affine and "#define RMC_AFFINE_COORDINATES " not in generated:
        parser.error("Expected CUDA source generated with --epa-affine")
    generated = generated.replace("#define RMC_AUDIT_CONVEX_SUPPORT\n", "", 1)
    args.output.mkdir()
    with ThreadPoolExecutor(max_workers=2) as pool:
        reference = pool.submit(compile_operator, args.output / "warp.cu", original, args.epa_affine)
        candidate = pool.submit(compile_operator, args.output / "rumoca.cu", generated, args.epa_affine)
        reference_binary, candidate_binary = reference.result(), candidate.result()
    vertices, weights, counts = samples(load_witnesses(args.witnesses))
    with wp.ScopedDevice("cuda:0"):
        inputs = [wp.array(array) for array in (vertices, weights, counts)]
        expected = run(reference_binary, inputs, args.epa_affine)
        actual = run(candidate_binary, inputs, args.epa_affine)
    evidence = compare(expected, actual, vertices, weights, counts)
    (args.output / "comparison.json").write_text(json.dumps(evidence, indent=2) + "\n")
    print(json.dumps(evidence), flush=True)
    if any(entry["mismatches"] for operator in evidence.values() for entry in operator.values()):
        raise RuntimeError("Generated simplex operators differ from the independent Warp reference")


if __name__ == "__main__":
    main()
