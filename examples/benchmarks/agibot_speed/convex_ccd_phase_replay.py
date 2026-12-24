"""Compare CCD dispatch and witness inflation with the captured Warp phases."""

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
from convex_support_warp import BLOCK, CCD_GJK_PHASE, CCD_INFLATE, SM
from cuda_replay import Kernel, dimensions
from reference import check_gpu_versions


PHASE_WORDS = 70
INFLATION_WORDS = 7


def compile_replay(source, path):
    gjk, = CCD_GJK_PHASE.finditer(source)
    inflate, = CCD_INFLATE.finditer(source)
    symbols = {
        "CCD_TEST_GEOM": re.search(r"\b(Geom_\w+)&? var_geom1", gjk[1])[1],
        "CCD_TEST_GJK_RESULT": gjk["result"],
        "CCD_TEST_GJK_PHASE": gjk["entry"],
        "CCD_TEST_INFLATE": inflate["entry"],
        "CCD_TEST_PHASE_WORDS": str(PHASE_WORDS),
        "CCD_TEST_INFLATION_WORDS": str(INFLATION_WORDS),
    }
    replay = Path(__file__).with_suffix(".cuh").read_text()
    for name, symbol in symbols.items():
        replay = replay.replace(name, symbol)
    path.write_text(source[:gjk.end()] + "\n" + replay)
    cubin = path.with_suffix(".cubin")
    build.build_cuda(str(path), SM, str(cubin), pch_dir=context.runtime.get_nvrtc_pch_dir())
    return cubin


def samples():
    rng = np.random.default_rng(782)
    data = np.empty((1024, 5, 3), dtype=np.float32)
    data[:, 0, :2] = rng.choice([0, 0.04, 0.12, 0.2], (1024, 2))
    data[:, 0, 2] = rng.choice([0, 0.25, 1e32], 1024)
    data[:, 1, 0] = rng.uniform(0.05, 2, 1024)
    data[:, 1, 1:] = rng.uniform(-0.18, 0.18, (1024, 2))
    data[:, 2:4] = rng.uniform(-5, 5, (1024, 2, 3))
    data[:, 4, 0] = rng.uniform(-1, 1, 1024)
    data[:, 4, 1:] = rng.choice([0, 0.04, 0.125, 0.2, 0.6], (1024, 2))
    data[::13, 3] = data[::13, 2]
    return data


def evaluate(binary, inputs, entry, width):
    kernel = Kernel(binary, entry)
    try:
        count = inputs.shape[0]
        output = wp.empty((count, width), dtype=wp.uint32)
        args = [ct.c_uint64(inputs.ptr), ct.c_int(count), ct.c_uint64(output.ptr)]
        kernel.launch(dimensions(ceil(count / BLOCK), BLOCK), args)
        return output.numpy()
    finally:
        kernel.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reference", type=Path, help="Generated CCD sources retaining the captured dispatch")
    parser.add_argument("candidate", type=Path, help="Generated CCD sources built with --ccd-phase")
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    wp.init()
    reference, candidate = ((directory / (CAPSULE_MESH + ".cu")).read_text()
                            for directory in (args.reference, args.candidate))
    if "#define RMC_CCD_GJK " in reference or "#define RMC_CCD_GJK " not in candidate:
        parser.error("Expected captured and generated CCD phase dispatch from separate builds")
    args.output.mkdir()
    with ThreadPoolExecutor(max_workers=2) as pool:
        first = pool.submit(compile_replay, reference, args.output / "warp.cu")
        second = pool.submit(compile_replay, candidate, args.output / "rumoca.cu")
        first, second = first.result(), second.result()
    inputs = samples()
    expected = np.empty((len(inputs), PHASE_WORDS + INFLATION_WORDS), dtype=np.uint32)
    actual = np.empty_like(expected)
    with wp.ScopedDevice("cuda:0"):
        # Warp's production CCD launches specialize on the geometry pair.
        for index, shape in enumerate(("sphere", "capsule", "box")):
            selected = slice(index, None, 3)
            device_inputs = wp.array(np.ascontiguousarray(inputs[selected]), dtype=wp.vec3)
            expected[selected, :PHASE_WORDS] = evaluate(first, device_inputs, f"replay_ccd_{shape}", PHASE_WORDS)
            actual[selected, :PHASE_WORDS] = evaluate(second, device_inputs, f"replay_ccd_{shape}", PHASE_WORDS)
        device_inputs = wp.array(inputs, dtype=wp.vec3)
        expected[:, PHASE_WORDS:] = evaluate(first, device_inputs, "replay_ccd_inflate", INFLATION_WORDS)
        actual[:, PHASE_WORDS:] = evaluate(second, device_inputs, "replay_ccd_inflate", INFLATION_WORDS)
    np.savez(args.output / "comparison.npz", expected=expected, actual=actual)
    gpu_epa = expected[:, 0].astype(bool)
    cutoff = expected[:, 2].view(np.float32) == np.float32(1e30)
    shallow = ~gpu_epa & (expected[:, 9] > 0)
    mismatches = np.any(expected != actual, axis=1)
    result = dict(cases=len(expected), epa=int(gpu_epa.sum()), cutoff=int(cutoff.sum()),
                  shallow=int(shallow.sum()), mismatches=int(mismatches.sum()))
    print(json.dumps(result), flush=True)
    assert all(result[field] for field in ("epa", "cutoff", "shallow"))
    np.testing.assert_array_equal(actual, expected)


if __name__ == "__main__":
    main()
