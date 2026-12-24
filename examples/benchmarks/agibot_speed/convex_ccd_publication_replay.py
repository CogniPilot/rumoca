"""Compare convex contact frames, material resolution, and publication against Warp."""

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
from convex_support_warp import BLOCK, CCD_FRAME, CCD_MATERIAL, CCD_WRITE, SM
from cuda_replay import Kernel, dimensions
from reference import check_gpu_versions


def compile_replay(source, path):
    frame, = CCD_FRAME.finditer(source)
    material, = CCD_MATERIAL.finditer(source)
    write, = CCD_WRITE.finditer(source)
    replay = Path(__file__).with_suffix(".cuh").read_text()
    for label, function in (("FRAME", frame), ("MATERIAL", material), ("WRITE", write)):
        replay = replay.replace(f"CCD_TEST_{label}", function["entry"])
    path.write_text(source[:write.end()] + "\n" + replay)
    cubin = path.with_suffix(".cubin")
    build.build_cuda(str(path), SM, str(cubin), pch_dir=context.runtime.get_nvrtc_pch_dir())
    return cubin


def samples():
    inputs = np.random.default_rng(394).uniform(-0.9, 0.9, (1024, 3)).astype(np.float32)
    inputs[:8] = [[0, 0, 0], [1, 0, 0], [0, -2, 0], [0, 0, 3],
                  [2, 1, -2], [2, -1, 2], [1e-20, -1e-20, 0], [0, 0, 1e-23]]
    return inputs


def evaluate(binary, inputs, name, width, dtype):
    kernel = Kernel(binary, f"replay_ccd_{name}")
    try:
        count = inputs.shape[0]
        output = wp.empty((count, width), dtype=dtype)
        args = [ct.c_uint64(inputs.ptr), ct.c_int(count), ct.c_uint64(output.ptr)]
        kernel.launch(dimensions(ceil(count / BLOCK), BLOCK), args)
        return output.numpy().view(np.uint32)
    finally:
        kernel.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reference", type=Path, help="Generated CCD sources retaining Warp publication")
    parser.add_argument("candidate", type=Path, help="Generated CCD sources built with --ccd-publish")
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    wp.init()
    reference, candidate = ((directory / (CAPSULE_MESH + ".cu")).read_text()
                            for directory in (args.reference, args.candidate))
    marker = "#define RMC_SUPPORT_CCD_PUBLICATION "
    if marker in reference or marker not in candidate:
        parser.error("Expected captured and generated publication from separate CCD builds")
    args.output.mkdir()
    with ThreadPoolExecutor(max_workers=2) as pool:
        first = pool.submit(compile_replay, reference, args.output / "warp.cu")
        second = pool.submit(compile_replay, candidate, args.output / "rumoca.cu")
        first, second = first.result(), second.result()
    mismatches = {}
    with wp.ScopedDevice("cuda:0"):
        inputs = wp.array(samples(), dtype=wp.vec3)
        for name, width, dtype in (("frame", 9, wp.float32), ("material", 16, wp.float32), ("write", 43, wp.uint32)):
            expected = evaluate(first, inputs, name, width, dtype)
            actual = evaluate(second, inputs, name, width, dtype)
            mismatches[name] = int(np.count_nonzero(np.any(expected != actual, axis=1)))
            np.savez(args.output / f"{name}.npz", expected=expected, actual=actual)
            if name == "write":
                assert set(expected[:, 1]) == {0, 1, 2}
                assert {1, 3} <= set(expected[:, 30])
                assert {1, 2, 3} <= set(expected[:, 40])
    print(json.dumps(dict(cases=inputs.shape[0], mismatches=mismatches)), flush=True)
    if any(mismatches.values()):
        raise SystemExit("Convex contact publication disagrees with the pinned Warp routines")


if __name__ == "__main__":
    main()
