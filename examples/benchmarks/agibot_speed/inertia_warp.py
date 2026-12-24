"""Run Modelica's indexed inertia load with Warp's cooperative POTRF/POTRS deployment."""

import argparse
from contextlib import contextmanager
import ctypes as ct
import json
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

from mujoco_warp._src import smooth
from mujoco_warp._src.types import TileSet
import numpy as np
import warp as wp
from warp._src import build, context

from cuda_replay import Kernel, emit_cuda
from reference import check_gpu_versions

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089InertiaTileLoad"
KERNEL = "Agibot089InertiaSolve"
SM86 = 86
WIDTH = 61
ENTRIES = 654
LANES = 32


def load_binding(path):
    owner, = json.loads((path / "loader.json").read_text())["owners"]
    mass, index = owner["inputs"]
    cell, = owner["outputs"]
    float32 = {"kind": "real", "profile": {"format": "binary32"}}
    if (
        mass["dimensions"] != [ENTRIES] or mass["scalar"] != float32
        or index["dimensions"] or index["scalar"]["kind"] != "integer"
        or cell["value_type"]["dimensions"] or cell["value_type"]["scalar"] != float32
    ):
        raise RuntimeError("Unexpected ABI for the checked inertia tile load")
    if has_frame_storage(owner["body"]):
        raise RuntimeError("The inertia loader must execute without a resident call frame")
    return owner["id"]


def has_frame_storage(node):
    if isinstance(node, list):
        return any(has_frame_storage(value) for value in node)
    if not isinstance(node, dict):
        return False
    if (frame := node.get("host_workspace")) is not None:
        if frame["child_offset"] or any(value is not None for field in ("slots", "registers", "payloads")
                                        for value in frame[field]):
            return True
    return any(has_frame_storage(value) for value in node.values())


def export(args):
    args.output = args.output.resolve()
    args.output.mkdir()
    generated = emit_cuda(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-inertia-tile-load",
        {"loader.json": '{"owners": {{ typed_pure_calls.owners|tojson }}}'},
    )
    owner = load_binding(generated)
    source = generated / "inertia_warp.cu"
    source.write_text(
        (generated / (FIXTURE + "_ode.cu")).read_text()
        + f"\n#define RMC_INERTIA_LOAD rumoca_pure_{owner}\n"
        + (SOURCE / "inertia_warp.cu").read_text(),
    )
    bundle = SimpleNamespace(ltoirs={}, ltoirs_decl={}, fatbins={})
    for name, kind, signature in (("potrf", 2, "(float*, int*)"), ("potrs", 3, "(float*, float*)")):
        build.build_lto_solver(WIDTH, WIDTH, 1, name, kind, -1, -1, "rowmajor", "rowmajor", 0, SM86, 5,
                               LANES, signature, bundle)
    cubin = source.with_suffix(".cubin")
    build.build_cuda(
        str(source), SM86, str(cubin), pch_dir=context.runtime.get_nvrtc_pch_dir(), fuse_fp=False,
        ltoirs=list(bundle.ltoirs.values()), fatbins=list(bundle.fatbins.values()),
    )
    return cubin


def launch_geometry(report, worlds):
    solves = [node for node in report["kernel_launches"]
              if node["kernel"].startswith("_tile_cholesky_factorize_solve_block__")]
    if len(solves) != 2 or any(node["blockX"] != LANES or node["gridX"] != report["worlds"] for node in solves):
        raise RuntimeError("Expected both Warp inertia solves to launch one warp per world")
    geometry = tuple(key for key in solves[0] if key.startswith(("grid", "block")))
    if any(solves[0][key] != solves[1][key] for key in (*geometry, "dynamicSharedMemory")):
        raise RuntimeError("Warp uses different launch geometry for the two inertia solves")
    launch = {key: solves[0][key] for key in geometry}
    launch["gridX"] = worlds
    return launch, solves[0]["dynamicSharedMemory"]


class CooperativeInertiaStage:
    def __init__(self, cubin, report, worlds, index):
        self.worlds = worlds
        self.index = index
        self.launch, self.shared = launch_geometry(report, worlds)
        self.status = wp.zeros(worlds, dtype=wp.int32)
        self.kernel = Kernel(cubin, KERNEL)

    def launch_solve(self, mass, rhs, output):
        buffers = [self.index, mass, rhs, output, self.status]
        arguments = [ct.c_uint64(buf.ptr) for buf in buffers] + [ct.c_uint(self.worlds)]
        self.kernel.launch(self.launch, arguments, shared_bytes=self.shared)

    @contextmanager
    def replace(self, model, data):
        calls = []

        def dispatch(m, d, mass, factor, diagonal, output, rhs, store_factor=True):
            if m is not model or d is not data or store_factor or factor.shape[1] > m.qLD_block_total:
                raise RuntimeError("Unexpected solve outside the single dense-tile fixture")
            calls.append(mass is d.M)
            self.launch_solve(mass, rhs, output)

        with patch.object(smooth, "factor_solve_i", dispatch):
            yield
        if calls != [True, False]:
            raise RuntimeError("Expected the smooth and damping-adjusted inertia solves")

    def close(self):
        wp.synchronize()
        self.kernel.close()


def replay(cubin, report, trace, worlds):
    mass = trace["packed_mass"].reshape(-1, ENTRIES)
    rhs = trace["rhs"].reshape(-1, WIDTH)
    expected = trace["solution"].reshape(-1, WIDTH)
    indices = wp.array(trace["tile_indices"].flatten(), dtype=wp.int32)
    cases = np.arange(worlds) % len(mass)
    stage = CooperativeInertiaStage(cubin, report, worlds, indices)
    try:
        packed = wp.array(mass[cases])
        force = wp.array(rhs[cases])
        output = wp.empty((worlds, WIDTH), dtype=wp.float32)
        stage.launch_solve(packed, force, output)
        np.testing.assert_array_equal(stage.status.numpy(), 0)
        np.testing.assert_array_equal(output.numpy().view(np.uint32), expected[cases].view(np.uint32))
        return dict(worlds=worlds, threads=LANES, shared_bytes=stage.shared, bit_exact_scalars=worlds * WIDTH,
                    distinct_systems=min(worlds, len(mass)), **stage.kernel.resources())
    finally:
        stage.close()


def verify_failed_pivot(cubin, report, trace):
    """Check that nonpositive and nonfinite inertia pivots publish the stock result."""
    worlds = 3
    gather = trace["tile_indices"].reshape(WIDTH, WIDTH)
    diagonal = np.diag(gather)
    packed = np.zeros((worlds, ENTRIES), dtype=np.float32)
    packed[:, diagonal] = 1
    packed[1, diagonal[0]] = -1
    packed[2, diagonal[-1]] = np.nan
    mass = wp.array(packed)
    rhs = wp.full((worlds, WIDTH), 1.0, dtype=wp.float32)
    stock = wp.empty_like(rhs)
    candidate = wp.empty_like(rhs)
    index = wp.array(gather.ravel(), dtype=wp.int32)
    first = wp.zeros(1, dtype=wp.int32)
    tile = TileSet(first, WIDTH, index)
    tree = wp.zeros(WIDTH, dtype=wp.int32)
    awake = wp.zeros((worlds, 1), dtype=wp.int32)
    unused_factor = wp.empty((worlds, 0), dtype=wp.float32)
    original = smooth._tile_cholesky_factorize_solve_block(tile, False, False)
    wp.launch_tiled(original, dim=(worlds, 1), block_dim=LANES,
                    inputs=[tree, first, mass, awake, index, first, rhs, stock], outputs=[unused_factor])
    stage = CooperativeInertiaStage(cubin, report, worlds, index)
    try:
        stage.launch_solve(mass, rhs, candidate)
        np.testing.assert_array_equal(stage.status.numpy(), 0)
        want, got = stock.numpy(), candidate.numpy()
        np.testing.assert_array_equal(got.view(np.uint32), want.view(np.uint32))
        np.testing.assert_array_equal(np.isnan(got).any(axis=1), [False, True, True])
        return dict(worlds=worlds, invalid_inertia_pivots=2, bit_exact_scalars=worlds * WIDTH)
    finally:
        stage.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("trace", type=Path, nargs="+")
    parser.add_argument("--cubin", type=Path)
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    if report["fixture"]["cuda_sm"] != SM86:
        parser.error("Expected a pinned sm86 deployment")
    with wp.ScopedDevice("cuda:0"):
        cubin = export(args) if args.cubin is None else args.cubin
        with np.load(args.trace[0]) as archive:
            print(json.dumps(verify_failed_pivot(cubin, report, archive)), flush=True)
        for trace in args.trace:
            with np.load(trace) as archive:
                metrics = replay(cubin, report, dict(archive), report["worlds"])
            print(json.dumps(dict(trace=str(trace), **metrics)), flush=True)


if __name__ == "__main__":
    main()
