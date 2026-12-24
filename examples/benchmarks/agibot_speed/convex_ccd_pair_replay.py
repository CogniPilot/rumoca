"""Compare world-indexed convex pair margins and gaps against Warp."""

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
from convex_support_warp import BLOCK, CCD_PAIR_MARGIN, SM
from cuda_replay import Kernel, dimensions
from reference import check_gpu_versions


def compile_replay(source, path):
    margin, = CCD_PAIR_MARGIN.finditer(source)
    margin_entry = re.search(r"\b(contact_margin_gap_\d+)\(", margin[1])[1]
    replay = Path(__file__).with_suffix(".cuh").read_text()
    replay = replay.replace("CCD_TEST_MARGIN", margin_entry)
    path.write_text(source[:margin.end()] + "\n" + replay)
    cubin = path.with_suffix(".cubin")
    build.build_cuda(str(path), SM, str(cubin), pch_dir=context.runtime.get_nvrtc_pch_dir())
    return cubin


def evaluate(binary, inputs):
    kernel = Kernel(binary, "replay_ccd_pair")
    try:
        count = inputs.shape[0]
        output = wp.empty((count, 2), dtype=wp.float32)
        args = [ct.c_uint64(inputs.ptr), ct.c_int(count), ct.c_uint64(output.ptr)]
        kernel.launch(dimensions(ceil(count / BLOCK), BLOCK), args)
        return output.numpy().view(np.uint32)
    finally:
        kernel.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reference", type=Path, help="Generated CCD sources retaining Warp pair margins")
    parser.add_argument("candidate", type=Path, help="Generated CCD sources built with --ccd-pair")
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    wp.init()
    reference, candidate = ((directory / (CAPSULE_MESH + ".cu")).read_text()
                            for directory in (args.reference, args.candidate))
    marker = "#define RMC_CCD_WORKSPACE_ID "
    if marker in reference or marker not in candidate:
        parser.error("Expected captured and generated pair evaluators from separate CCD builds")
    args.output.mkdir()
    with ThreadPoolExecutor(max_workers=2) as pool:
        first = pool.submit(compile_replay, reference, args.output / "warp.cu")
        second = pool.submit(compile_replay, candidate, args.output / "rumoca.cu")
        first, second = first.result(), second.result()
    margins = np.random.default_rng(731).uniform(0, 0.25, size=(1024, 4)).astype(np.float32)
    margins[:3] = [[0, 0, 0, 0], [0, 0.01, 0.01, 0], [0.25, 0, 0, 0.25]]
    with wp.ScopedDevice("cuda:0"):
        inputs = wp.array(margins, dtype=wp.vec4)
        expected, actual = evaluate(first, inputs), evaluate(second, inputs)
    mismatch = expected != actual
    np.savez(args.output / "comparison.npz", expected=expected, actual=actual, inputs=margins)
    print(json.dumps(dict(cases=len(expected), mismatches=int(mismatch.any(axis=1).sum()))), flush=True)
    np.testing.assert_array_equal(actual, expected)


if __name__ == "__main__":
    main()
