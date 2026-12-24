"""Replay Newton initial acceleration, inertia scaling and workspace initialization."""

import argparse
from contextlib import contextmanager
import json
from math import ceil, prod
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import smooth, solver
from mujoco_warp._src.types import ConeType, DisableBit, EnableBit, IntegratorType, SolverType
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

BLOCK = 256


def emit_preamble(args):
    real, integer, boolean = ("real", []), ("integer", []), ("boolean", [])
    fixture = Path(__file__).with_name("Agibot089NewtonInit.mo")
    generated, code = emit_resident_operators(
        args, fixture, "agibot-089-newton-init", "RMC_NEWTON_INIT",
        [
            ("ACCELERATION", [real, real, integer, boolean, boolean], []),
            ("DIAGONAL", [real, real], []),
            ("SCALE", [real], []),
        ],
    )
    preamble = generated / "newton_init.cuh"
    preamble.write_text(code + "\n")
    return preamble


@wp.func_native(r"""
    const int64_t rows = active;
    const void* inputs[] = {&smooth_value, &previous, &rows, &warm, &smooth_computed};
    float value;
    void* outputs[] = {&value};
    if (RMC_NEWTON_INIT_ACCELERATION(inputs, outputs, nullptr)) { asm volatile("trap;"); }
    return value;
""")
def initial_acceleration(smooth_value: float, previous: float, active: int, warm: bool, smooth_computed: bool) -> float:
    """Choose the target acceleration using the checked Modelica equation."""


@wp.func_native(r"""
    const void* inputs[] = {&trace, &diagonal};
    float value;
    void* outputs[] = {&value};
    if (RMC_NEWTON_INIT_DIAGONAL(inputs, outputs, nullptr)) { asm volatile("trap;"); }
    return value;
""")
def add_diagonal(trace: float, diagonal: float) -> float:
    """Perform one addition in the serial inertia trace."""


@wp.func_native(r"""
    const void* inputs[] = {&trace};
    float value;
    void* outputs[] = {&value};
    if (RMC_NEWTON_INIT_SCALE(inputs, outputs, nullptr)) { asm volatile("trap;"); }
    return value;
""")
def inertia_scale(trace: float) -> float:
    """Evaluate the clamped reciprocal in Float32."""


def arithmetic_kernels(preamble, warm, run_smooth):
    options = {"enable_backward": False, "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble)}

    # GPU ownership and publications from MuJoCo Warp 4.1.0 solver.py.
    # Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
    @wp.kernel(module="unique", module_options=options, grid_stride=False)
    def _initial_acceleration_generated(
        nefc: wp.array[int], previous: wp.array2d[float], smooth_value: wp.array2d[float],
        acceleration: wp.array2d[float], generalized_force: wp.array2d[float],
    ):
        world, axis = wp.tid()
        rows = nefc[world]
        acceleration[world, axis] = initial_acceleration(
            smooth_value[world, axis], previous[world, axis], rows, wp.static(warm), wp.static(run_smooth))
        if rows == 0:
            generalized_force[world, axis] = 0.0

    @wp.kernel(module="unique", module_options=options)
    def _inertia_scale_generated(
        nv: int, row_width: wp.array[int], row_offset: wp.array[int], mass: wp.array2d[float],
        ncdof: wp.array[int], cdof_dof: wp.array2d[int], output: wp.array[float],
    ):
        world = wp.tid()
        trace = float(0.0)
        for axis in range(nv):
            trace = add_diagonal(trace, mass[world, row_offset[axis] + row_width[axis] - 1])
        output[world] = inertia_scale(trace)

    return _initial_acceleration_generated, _inertia_scale_generated


# Workspace launches from MuJoCo Warp 4.1.0 solver.py.
# Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
@wp.kernel(grid_stride=True, enable_backward=False)
def _initialize_rows_generated(iterations: wp.array[int], search_dot: wp.array[float], done: wp.array[bool]):
    world = wp.tid()
    iterations[world] = 0
    done[world] = False
    search_dot[world] = 0.0


@wp.kernel(enable_backward=False)
def _skip_empty_generated(nefc: wp.array[int], done: wp.array[bool], remaining: wp.array[int]):
    world = wp.tid()
    if not done[world] and nefc[world] == 0:
        done[world] = True
        wp.atomic_sub(remaining, 0, 1)


@wp.kernel(grid_stride=True, enable_backward=False)
def _reset_changes_generated(quadratic: wp.array[int], state: wp.array[int]):
    world = wp.tid()
    quadratic[world] = 0
    state[world] = 0


@wp.kernel(enable_backward=False)
def _seed_force_generated(
    nf: wp.array[int], row_force: wp.array2d[float], friction_row: wp.array2d[int], cdof_dof: wp.array2d[int],
    changed: wp.array[int], done: wp.array[bool], generalized_force: wp.array2d[float],
):
    world, axis = wp.tid()
    if done[world] or changed[world] == 0:
        return
    value = float(0.0)
    if nf[world] > 0:
        row = friction_row[world, axis]
        if row >= 0:
            value = row_force[world, row]
    generalized_force[world, axis] = value


class NewtonInitStage:
    def __init__(self, model, data, preamble, report):
        if (model.nv != 61 or not model.is_sparse or model.opt.integrator != IntegratorType.EULER
                or model.opt.cone != ConeType.PYRAMIDAL or model.opt.solver != SolverType.NEWTON
                or model.opt.enableflags & EnableBit.SLEEP):
            raise RuntimeError("Expected the awake sparse Euler SONIC 089 solver")
        warm = not bool(model.opt.disableflags & DisableBit.WARMSTART)
        run_smooth = not smooth.skip_qacc_smooth(model, data)
        self.original = (
            solver._solve_init_dof(warm, True, run_smooth), solver._inertia_scale(False),
            solver._solve_init_efc, solver._solve_skip_empty_efc,
            solver._zero_change_counters, solver._init_qfrc_constraint_sparse(False, True),
        )
        self.generated = (
            *arithmetic_kernels(preamble.read_text(), warm, run_smooth),
            _initialize_rows_generated, _skip_empty_generated, _reset_changes_generated, _seed_force_generated,
        )
        world, axis = data.nworld, model.nv
        self.dimensions = ((world, axis), world, world, world, world, (world, axis))
        self.grids = tuple(ceil(prod(dim if isinstance(dim, tuple) else (dim,)) / BLOCK) for dim in self.dimensions)
        prefixes = ("_solve_init_dof__", "_inertia_scale__", "_solve_init_efc_", "_solve_skip_empty_efc_",
                    "_zero_change_counters_", "_init_qfrc_constraint_sparse__")
        for index, (prefix, grid, kernel) in enumerate(zip(prefixes, self.grids, self.generated)):
            matches = [item for item in report["kernel_launches"] if item["kernel"].startswith(prefix)]
            if (index != 3 or run_smooth) and (not matches or any(
                item["blockX"] != BLOCK or (world == report["worlds"] and item["gridX"] != grid) for item in matches
            )):
                raise RuntimeError(f"Unexpected Warp deployment for {prefix}")
            wp.load_module(module=kernel.module, device=data.qacc.device, block_dim=BLOCK)

    def stage_index(self, kernel, kwargs):
        index = self.original.index(kernel)
        if kwargs["dim"] != self.dimensions[index] or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError(f"Unexpected Newton initialization launch for {kernel.key}")
        return index

    @contextmanager
    def replace(self):
        launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel in self.original:
                kernel = self.generated[self.stage_index(kernel, kwargs)]
            return launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


def probe_initialization(model, data, stage):
    # Include an empty world, signed zeros and NaN payloads in the exact output check.
    empty = np.arange(data.nworld, dtype=np.int32) % 2
    wp.copy(data.nefc, wp.array(empty))
    data.qfrc_constraint.fill_(7.0)
    pattern = np.array([0x80000000, 0x7fc05555, 0xffc01234, 0], dtype=np.uint32)
    values = np.resize(pattern.view(np.float32), data.qacc.shape)
    wp.copy(data.qacc_warmstart, wp.array(values))
    wp.copy(data.qacc_smooth, wp.array(np.ascontiguousarray(values[:, ::-1])))
    wp.launch(stage.original[0], dim=data.qacc.shape, inputs=[data.nefc, data.qacc_warmstart, data.qacc_smooth],
              outputs=[data.qacc, data.qfrc_constraint])
    mass = np.zeros(data.M.shape, dtype=np.float32)
    first_diagonal = int(model.M_rowadr.numpy()[0] + model.M_rownnz.numpy()[0] - 1)
    special = np.array([0, -1, np.inf, np.nan, 1e-15, 1], dtype=np.float32)
    mass[:, first_diagonal] = np.resize(special, data.nworld)
    wp.copy(data.M, wp.array(mass))
    context = solver.create_solver_context(model, data, inplace_cholesky=True)
    solver.launch_inertia_scale(model, data.M, context.inertia_scale, data)
    context.done.fill_(True)
    wp.launch(stage.original[2], dim=data.nworld, outputs=[data.solver_niter, context.search_dot, context.done])
    remaining = wp.full(1, value=data.nworld, dtype=int)
    wp.launch(stage.original[3], dim=data.nworld, inputs=[data.nefc], outputs=[context.done, remaining])


def verify(preamble, report, model, worlds):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    engine.opt.graph_conditional = False
    stage = NewtonInitStage(engine, data, preamble, report)
    launch = wp.launch
    calls, scalars = [0] * len(stage.original), [0] * len(stage.original)
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.original:
            return launch(kernel, *args, **kwargs)
        index = stage.stage_index(kernel, kwargs)
        outputs = kwargs["outputs"]
        candidates = [wp.clone(out) for out in outputs]
        launch(stage.generated[index], *args, **dict(kwargs, outputs=candidates))
        result = launch(kernel, *args, **kwargs)
        calls[index] += 1
        for expected, actual in zip(outputs, candidates):
            scalars[index] += actual.size
            np.testing.assert_array_equal(actual.numpy().view(np.uint8), expected.numpy().view(np.uint8),
                                          err_msg=f"{kernel.key} output bits")
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
        probe_initialization(engine, data, stage)
    if not all(calls):
        raise RuntimeError(f"Expected all Newton initialization launches, found {calls}")
    return dict(worlds=worlds, steps=STEPS, launches=calls, bit_exact_scalars=scalars, grids=stage.grids, block=BLOCK)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--preamble", type=Path)
    parser.add_argument("--worlds", type=int)
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    worlds = report["worlds"] if args.worlds is None else args.worlds
    if worlds < 1 or report["fixture"]["cuda_sm"] != 86:
        parser.error("Expected a positive batch size and the pinned sm86 report")
    with wp.ScopedDevice("cuda:0"):
        preamble = args.preamble if args.preamble is not None else emit_preamble(args)
        print(json.dumps(verify(preamble, report, load(args.xml.resolve()), worlds)), flush=True)


if __name__ == "__main__":
    main()
