"""Replay SONIC 089 blocked Newton in one native CUDA block per world."""

import argparse
from contextlib import contextmanager
import ctypes as ct
import json
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

from mujoco_warp._src import solver
import numpy as np
import warp as wp
from warp._src import build
from warp._src import context

from blocked_newton import reuse_reference
from cuda_replay import Kernel, emit_resident_operators
from reference import check_gpu_versions

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089NewtonTileProducts"
KERNELS = ("Agibot089NewtonInitial", "Agibot089NewtonIteration")
SM86 = 86
LANES = 32
# The padded width and tile shapes come from the pinned m.nv=61, m.nv_pad=64 route.
PADDED = 64
COORDINATES = 61


def solver_lto(arch):
    """Request the same cuSolverDx instantiations as Warp's emitted kernel."""
    bundle = SimpleNamespace(ltoirs={}, ltoirs_decl={}, fatbins={})
    operations = (
        ("potrf", 2, 16, -1, -1, "rowmajor", 0, "(float*, int*)"),
        ("trsm", 4, 16, 0, 1, "colmajor", 1, "(float*, float*)"),
        ("trsm", 4, 1, 0, 1, "colmajor", 1, "(float*, float*)"),
        ("trsm", 4, 1, 0, 1, "rowmajor", 0, "(float*, float*)"),
    )
    for name, kind, rhs, side, diag, lhs_layout, fill, signature in operations:
        build.build_lto_solver(
            16, rhs, 1, name, kind, side, diag, lhs_layout, "rowmajor", fill, arch, 5, LANES, signature, bundle,
        )
    return bundle


def checked_bindings(path):
    dispatch = json.loads((path / "dispatch.json").read_text())
    bodies = json.loads((path / "points.json").read_text())
    subtile, = [entry for entry in dispatch["maps"] if entry["stage"]["result"]["dimensions"] == [4, 2]]
    vector, = [entry for entry in dispatch["maps"] if entry["stage"]["result"]["dimensions"] == []]
    terms, = [entry for entry in dispatch["maps"] if entry["stage"]["result"]["dimensions"] == [2]]
    for entry, points, inputs in (
        (subtile, LANES, [[32, 4, 16], [32, 2, 16], [32, 4, 2]]),
        (vector, 16, [[16, 16], [16], [16]]),
        (terms, LANES, [[64], [64]]),
    ):
        stage = entry["stage"]
        float32 = {"kind": "real", "profile": {"format": "binary32"}}
        if (stage["first"], entry["block_threads"], stage["points"]) != (1, LANES, points):
            raise RuntimeError("Unexpected generated tile domain")
        if ([arg["dimensions"] for _, arg in stage["inputs"]] != inputs
                or [index for index, _ in stage["inputs"]] != list(range(len(inputs)))
                or any(value["scalar"] != float32 for _, value in stage["inputs"])
                or stage["result"]["scalar"] != float32):
            raise RuntimeError("Unexpected generated tile ABI")
    matrix_point = bodies.get(str(subtile["family"]))
    if matrix_point is None:
        raise RuntimeError("Expected the checked subtile body in the standalone Map")
    call, = [entry["operation"] for entry in matrix_point["operations"]
             if entry["operation"]["operation"] == "call"]
    if (
        call["assertion_forwarding"] or call["state_arguments"] or call["runtime_arguments"]
        or len(call["arguments"]) != 3 or len(call["destinations"]) != 1
    ):
        raise RuntimeError("The matrix point does not call one pure three-input subtile body")
    symbol = call.get("callee_symbol", call["owner"])
    workspace = max(subtile["workspace_bytes"], vector["workspace_bytes"], terms["workspace_bytes"], 8)

    def point_symbol(entry):
        family = entry["family"]
        if str(family) in bodies:
            return f"rumoca_cuda_map_point_{family}"
        return f'rumoca_pure_{family}_region_{entry["stage"]["operation"]}_map'

    return {
        "subtile": f"rumoca_pure_{symbol}", "vector_point": point_symbol(vector),
        "search_point": point_symbol(terms),
        "workspace": (workspace + 7) // 8 * 8,
    }


def export(args):
    scalar, row = ("real", []), ("real", [16])
    signatures = (
        ("SUBTILE", [("real", [4, 16]), ("real", [2, 16]), ("real", [4, 2])], [4, 2]),
        ("VECTOR_POINT", [row, row, scalar], []),
        ("SEARCH_POINT", [("real", [64]), ("real", [64]), ("integer", [])], [2]),
    )
    path, operators = emit_resident_operators(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-newton-tile-products", "RMC_NEWTON", signatures,
    )
    source = path / "newton_warp.cu"
    source.write_text(operators + "\n" + (SOURCE / "newton_warp.cu").read_text())
    bundle = solver_lto(SM86)
    cubin = source.with_suffix(".cubin")
    build.build_cuda(
        str(source), SM86, str(cubin), pch_dir=context.runtime.get_nvrtc_pch_dir(), fuse_fp=False,
        ltoirs=list(bundle.ltoirs.values()), fatbins=list(bundle.fatbins.values()),
    )
    return cubin


def legacy_workspace(cubin, worlds):
    if (cubin.parent / "resident_operators.cuh").is_file():
        return None
    stride = checked_bindings(cubin.parent)["workspace"]
    return wp.empty(worlds * LANES * stride, dtype=wp.uint8)


def launch_arguments(arrays, workspace, worlds):
    return [ct.c_uint64(array.ptr) for array in arrays] + [
        ct.c_uint64(0 if workspace is None else workspace.ptr), ct.c_uint(worlds),
    ]


def warp_launch(report, mode, worlds):
    prefix = "_update_gradient_cholesky_blocked"
    if mode:
        prefix += "_skip_unchanged"
    stage = next(node for node in report["kernel_launches"] if node["kernel"].startswith(prefix + "__"))
    if stage["blockX"] != LANES or stage["gridX"] != report["worlds"]:
        raise RuntimeError("Expected the reference to launch one warp per world")
    launch = {axis: stage[axis] for axis in ("gridX", "gridY", "gridZ", "blockX", "blockY", "blockZ")}
    launch["gridX"] = worlds
    return launch, stage["dynamicSharedMemory"]


class CooperativeNewtonStage:
    """Bind the generated block to Warp's resident FP32 solver buffers."""

    def __init__(self, model, data, cubin, deployment):
        if (model.nv, model.nv_pad) != (COORDINATES, PADDED) or not model.is_sparse:
            raise RuntimeError("Unexpected cooperative Newton fixture")
        report = json.loads(deployment.read_text())
        self.launches = [warp_launch(report, mode, data.nworld) for mode in (False, True)]
        self.workspace = legacy_workspace(cubin, data.nworld)
        self.status = wp.zeros(data.nworld, dtype=wp.int32)
        self.kernel = Kernel(cubin, KERNELS[0])
        self.functions = (self.kernel.function, self.kernel.entry(KERNELS[1]))

    @contextmanager
    def replace(self, model, data):
        calls = set()

        def dispatch(m, d, ctx, skip_unchanged=False, skip_noflip=False, compact=False):
            if m is not model or d is not data or compact or skip_unchanged != skip_noflip:
                raise RuntimeError("Unexpected cooperative Newton dispatch")
            calls.add(skip_unchanged)
            arrays = [ctx.h, ctx.grad, ctx.done, ctx.quad_changed_count, ctx.state_changed_count,
                      ctx.hfactor, ctx.search, ctx.search_dot, ctx.newton_decrement, self.status]
            arguments = launch_arguments(arrays, self.workspace, d.nworld)
            launch, shared = self.launches[skip_unchanged]
            self.kernel.launch(launch, arguments, function=self.functions[skip_unchanged], shared_bytes=shared)

        with patch.object(solver, "_cholesky_factorize_solve", dispatch):
            yield
        if calls != {False, True}:
            raise RuntimeError("Expected initial and iterative cooperative Newton launches")

    def close(self):
        wp.synchronize()
        self.kernel.close()


def replay_inputs(trace, worlds, iterative):
    case = np.arange(worlds) % len(trace["initial_h"])
    gradient = trace["initial_grad"].copy()
    expected = {key: trace["initial_" + key][case].copy() for key in (
        "hfactor", "search", "search_dot", "newton_decrement",
    )}
    flags = np.arange(worlds) % 4
    reuse = (flags == 1) & iterative
    done = (flags == 2) & iterative
    skip_no_flip = (flags == 3) & iterative
    skip = done | skip_no_flip
    if iterative:
        cached = reuse_reference(trace)
        rolled = cached["initial_grad"][case]
        for key in ("search", "search_dot", "newton_decrement"):
            expected[key][reuse] = cached["initial_" + key][case[reuse]]
    gradients = gradient[case]
    if iterative:
        gradients[reuse] = rolled[reuse]
    initial_factor = trace["initial_hfactor"][case].copy() if iterative else np.zeros_like(expected["hfactor"])
    initial_factor[skip] = np.float32(-123.25)
    expected["hfactor"][skip] = initial_factor[skip]
    for key in ("search", "search_dot", "newton_decrement"):
        expected[key][skip] = np.float32(-123.25)
    return case, gradients, initial_factor, expected, reuse, done, skip_no_flip


def replay(cubin, report, trace, worlds, iterative):
    case, gradients, initial_factor, expected, reuse, done, skip_no_flip = replay_inputs(trace, worlds, iterative)
    launch, shared = warp_launch(report, iterative, worlds)
    kernel = Kernel(cubin, KERNELS[iterative])
    try:
        inputs = [
            wp.array(trace["initial_h"][case]), wp.array(gradients), wp.array(done),
            wp.array((~reuse).astype(np.int32)), wp.array((~skip_no_flip).astype(np.int32)),
        ]
        outputs = [wp.array(initial_factor)] + [
            wp.array(np.full_like(expected[key], -123.25)) for key in ("search", "search_dot", "newton_decrement")
        ]
        status = wp.array(np.full(worlds, -7, dtype=np.int32))
        workspace = legacy_workspace(cubin, worlds)
        arguments = launch_arguments(inputs + outputs + [status], workspace, worlds)
        kernel.launch(launch, arguments, shared_bytes=shared)
        np.testing.assert_array_equal(status.numpy(), np.where(done | skip_no_flip, -7, 0))
        compared = {}
        row, column = np.triu_indices(PADDED)
        for (key, want), output in zip(expected.items(), outputs, strict=True):
            got = output.numpy()
            if key == "hfactor":
                got, want = got[:, row, column], want[:, row, column]
            np.testing.assert_array_equal(got.view(np.uint32), want.view(np.uint32), err_msg=key)
            compared[key] = got.size
        return dict(grid=launch["gridX"], threads=launch["blockX"], dynamic_shared_bytes=shared,
                    compared=compared, reuse_worlds=int(reuse.sum()), skipped_worlds=int((done | skip_no_flip).sum()),
                    **kernel.resources())
    finally:
        wp.synchronize()
        kernel.close()


def verify_augmented_pivot(cubin, report, iterative):
    """Compare Warp's publication for an SPD matrix with an invalid augmented border."""
    worlds = 4
    hessian = wp.array(np.broadcast_to(np.eye(PADDED, dtype=np.float32), (worlds, PADDED, PADDED)).copy())
    gradients = np.zeros((worlds, PADDED, 1), dtype=np.float32)
    invalid = np.array([False, True, False, True])
    # A gradient of this size makes the last augmented Schur pivot negative.
    gradients[:, 2, 0] = np.where(invalid, 2e15, 1.0)
    gradient = wp.array(gradients)
    done = wp.zeros(worlds, dtype=wp.bool)
    changed = wp.full(worlds, 1, dtype=wp.int32)
    count = wp.full(worlds, COORDINATES, dtype=wp.int32)
    reference = [
        wp.zeros_like(hessian), wp.zeros((worlds, COORDINATES, 1), dtype=wp.float32),
        wp.zeros(worlds, dtype=wp.float32), wp.zeros(worlds, dtype=wp.float32),
    ]
    candidate = [wp.clone(value) for value in reference]
    status = wp.full(worlds, -1, dtype=wp.int32)
    workspace = legacy_workspace(cubin, worlds)
    if iterative:
        original = solver._update_gradient_cholesky_blocked_skip_unchanged(16, PADDED, COORDINATES, True)
        options = [changed, changed]
    else:
        original = solver._update_gradient_cholesky_blocked(16, PADDED, COORDINATES)
        options = []
    wp.launch_tiled(original, dim=worlds, block_dim=LANES,
                    inputs=[count, done, gradient, hessian, *options, reference[0]], outputs=reference[1:])
    launch, shared = warp_launch(report, iterative, worlds)
    kernel = Kernel(cubin, KERNELS[iterative])
    try:
        buffers = [hessian, gradient, done, changed, changed, *candidate, status]
        arguments = launch_arguments(buffers, workspace, worlds)
        kernel.launch(launch, arguments, shared_bytes=shared)
        np.testing.assert_array_equal(status.numpy(), 0)
        row, column = np.triu_indices(PADDED)
        for field, left, right in zip(("hfactor", "search", "search_dot", "newton_decrement"),
                                       reference, candidate, strict=True):
            expected, actual = left.numpy(), right.numpy()
            if field == "hfactor":
                expected, actual = expected[:, row, column], actual[:, row, column]
            np.testing.assert_array_equal(actual.view(np.uint32), expected.view(np.uint32), err_msg=field)
        np.testing.assert_array_equal(np.isnan(candidate[2].numpy()), invalid)
        return dict(worlds=worlds, invalid_augmented_pivots=int(invalid.sum()), iterative=iterative)
    finally:
        wp.synchronize()
        kernel.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("trace", type=Path, nargs="+")
    parser.add_argument("--cubin", type=Path)
    parser.add_argument("--worlds", type=int)
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    worlds = report["worlds"] if args.worlds is None else args.worlds
    if worlds < 4 or report["fixture"]["cuda_sm"] != SM86:
        parser.error("Expected at least four worlds and a pinned sm86 deployment")
    with wp.ScopedDevice("cuda:0"):
        cubin = args.cubin if args.cubin is not None else export(args)
        for iterative in (False, True):
            print(json.dumps(verify_augmented_pivot(cubin, report, iterative)), flush=True)
        for path in args.trace:
            with np.load(path) as archive:
                trace = dict(archive)
            for mode, iterative in (("initial", False), ("iterative", True)):
                metrics = replay(cubin, report, trace, worlds, iterative)
                print(json.dumps(dict(trace=str(path), mode=mode, **metrics)), flush=True)


if __name__ == "__main__":
    main()
