"""Compare live SONIC 089 sparse Hessian seed, group accumulation, and update launches."""

import argparse
from contextlib import contextmanager
from functools import lru_cache
import json
from math import ceil, prod
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import solver
from mujoco_warp._src.types import ConeType, ConstraintState, DeterminismType, IntegratorType, SolverType
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators, resident_call_preamble
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089LiveHessian"
SECTOR = 8
LANES = 32
SIZE = 64
BLOCK = 256
Vec4b = wp.types.vector(length=4, dtype=wp.bool)


def emit_preamble(args):
    real, boolean = ("real", []), ("boolean", [])
    signatures = (
        ("SEED", [real] * 2 + [boolean] * 4, []),
        ("STEP", [real] * 4, []),
        ("UPDATE", [real] * 3 + [boolean], []),
    )
    generated, operators = emit_resident_operators(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-live-hessian", "RMC_HESSIAN", signatures,
    )
    path = generated / "live_hessian.cuh"
    path.write_text(operators)
    return path


@wp.func_native(r"""
    const void* inputs[] = {&inertia, &friction, &upper, &padded, &diagonal, &quadratic};
    float value;
    void* outputs[] = {&value};
    RMC_HESSIAN_FRAME
    return RMC_HESSIAN_SEED(inputs, outputs, nullptr RMC_HESSIAN_FRAME_ARG) ? NAN : value;
""")
def seed_value(inertia: float, friction: float, upper: bool, padded: bool, diagonal: bool, quadratic: bool) -> float:
    """Seed a Hessian entry from mass, identity padding, and quadratic friction."""


@wp.func_native(r"""
#ifdef RMC_HESSIAN_WORK
    const void* inputs[] = {left.c, right.c, weights.c, active.c};
    float value;
    void* outputs[] = {&value};
    alignas(8) unsigned char workspace[RMC_HESSIAN_WORK];
    return RMC_HESSIAN_GROUP(inputs, outputs, nullptr, workspace) ? NAN : value;
#else
    return NAN;
#endif
""")
def group_value(left: wp.vec4, right: wp.vec4, weights: wp.vec4, active: Vec4b) -> float:
    """Evaluate a packed group with an earlier CUDA preamble."""


@wp.func_native(r"""
#ifdef RMC_HESSIAN_STEP
    const void* inputs[] = {&left, &right, &weight, &partial};
    float value;
    void* outputs[] = {&value};
    return RMC_HESSIAN_STEP(inputs, outputs, nullptr) ? NAN : value;
#else
    return NAN;
#endif
""")
def group_step(left: float, right: float, weight: float, partial: float) -> float:
    """Accumulate one quadratic row in the reference order."""


@wp.func_native(r"""
    const void* inputs[] = {&left, &right, &weight, &active};
    float value;
    void* outputs[] = {&value};
    RMC_HESSIAN_FRAME
    return RMC_HESSIAN_UPDATE(inputs, outputs, nullptr RMC_HESSIAN_FRAME_ARG) ? NAN : value;
""")
def update_value(left: float, right: float, weight: float, active: bool) -> float:
    """Form the signed contribution of a row with changed membership."""


def kernel_options(preamble, block, deterministic_records=0):
    options = {"enable_backward": False, "block_dim": block,
               "extra_build_options": wp.ModuleBuildOptions(
                   extra_cuda_preamble=resident_call_preamble(preamble, "RMC_HESSIAN"))}
    if deterministic_records:
        options.update(deterministic=wp.DeterministicMode.RUN_TO_RUN, deterministic_max_records=deterministic_records)
    return options


# Sector ownership and triangular scatter scheduling follow MuJoCo Warp 4.1.0 solver.py.
# Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
def seed_kernel(preamble):
    @wp.kernel(module="unique", module_options=kernel_options(preamble, BLOCK), grid_stride=True)
    def _hessian_seed_generated(
        coordinates: int, mass_index: wp.array2d[int], friction_count: wp.array[int],
        mass: wp.array2d[float], diagonal: wp.array2d[float], state: wp.array2d[int],
        friction_address: wp.array2d[int], done: wp.array[bool], matrix: wp.array3d[float],
    ):
        world, i, lane = wp.tid()
        if done[world]:
            return
        n = matrix.shape[1]
        row_end = (i + 1) * n
        first = wp.max((i * n + wp.static(SECTOR) - 1) // wp.static(SECTOR), (i * n + i) // wp.static(SECTOR))
        last = (row_end - 1) // wp.static(SECTOR)
        for sector in range(first, last + 1):
            element = sector * wp.static(SECTOR) + lane
            row = wp.where(element >= row_end, i + 1, i)
            column = element - row * n
            inertia = float(0.0)
            friction = float(0.0)
            quadratic = bool(False)
            if column >= row and column < coordinates:
                packed = mass_index[column, row]
                if packed >= 0:
                    inertia = mass[world, packed]
                if column == row and friction_count[world] > 0:
                    address = friction_address[world, row]
                    if address >= 0 and state[world, address] == ConstraintState.QUADRATIC.value:
                        friction = diagonal[world, address]
                        quadratic = True
            matrix[world, row, column] = seed_value(inertia, friction, column >= row, row >= coordinates,
                                                    row == column, quadratic)

    return _hessian_seed_generated


@wp.func
def triangle(entry: int) -> wp.vec2i:
    column = int((wp.sqrt(float(8 * entry + 1)) - 1.0) * 0.5)
    return wp.vec2i(entry - column * (column + 1) // 2, column)


def group_kernel(preamble, block, records):
    resident = "#define RMC_HESSIAN_STEP " in preamble

    @wp.kernel(module="unique", module_options=kernel_options(preamble, block, records), grid_stride=True)
    def _hessian_groups_generated(
        first_row: wp.array2d[int], row_count: wp.array2d[int], group_count: wp.array[int],
        row_width: wp.array2d[int], row_address: wp.array2d[int], columns: wp.array3d[int],
        jacobian: wp.array3d[float], diagonal: wp.array2d[float], state: wp.array2d[int],
        done: wp.array[bool], slots: int, matrix: wp.array3d[float],
    ):
        world, slot, lane = wp.tid()
        if done[world]:
            return
        for group in range(slot, group_count[world], slots):
            first = first_row[world, group]
            rows = row_count[world, group]
            address = row_address[world, first]
            width = row_width[world, first]
            entries = width * (width + 1) // 2
            for entry in range(lane, entries, wp.static(LANES)):
                pair = triangle(entry)
                dof_row = columns[world, 0, address + pair[0]]
                dof_column = columns[world, 0, address + pair[1]]
                value = float(0.0)
                if wp.static(not resident):
                    left = wp.vec4(0.0)
                    right = wp.vec4(0.0)
                    weights = wp.vec4(0.0)
                    active = Vec4b(False)
                for member in range(rows):
                    row = first + member
                    if state[world, row] == ConstraintState.QUADRATIC.value:
                        index = row_address[world, row]
                        left_value = jacobian[world, 0, index + pair[0]]
                        right_value = jacobian[world, 0, index + pair[1]]
                        weight = diagonal[world, row]
                        if wp.static(resident):
                            value = group_step(left_value, right_value, weight, value)
                        else:
                            left[member] = left_value
                            right[member] = right_value
                            weights[member] = weight
                            active[member] = True
                if wp.static(not resident):
                    value = group_value(left, right, weights, active)
                if value != 0.0:
                    wp.atomic_add(matrix[world, wp.min(dof_row, dof_column)], wp.max(dof_row, dof_column), value)

    return _hessian_groups_generated


def update_kernel(preamble, records):
    @wp.kernel(module="unique", module_options=kernel_options(preamble, BLOCK, records), grid_stride=False)
    def _hessian_update_generated(
        row_width: wp.array2d[int], row_address: wp.array2d[int], columns: wp.array3d[int],
        jacobian: wp.array3d[float], diagonal: wp.array2d[float], state: wp.array2d[int],
        changed_rows: wp.array2d[int], changed_count: wp.array[int], slots: int,
        matrix: wp.array3d[float],
    ):
        world, slot, lane = wp.tid()
        for change in range(slot, changed_count[world], slots):
            row = changed_rows[world, change]
            weight = diagonal[world, row]
            quadratic = state[world, row] == ConstraintState.QUADRATIC.value
            width = row_width[world, row]
            address = row_address[world, row]
            entries = width * (width + 1) // 2
            for entry in range(lane, entries, wp.static(LANES)):
                pair = triangle(entry)
                i = address + pair[1]
                j = address + pair[0]
                value = update_value(jacobian[world, 0, i], jacobian[world, 0, j], weight, quadratic)
                if value != 0.0:
                    dof_i = columns[world, 0, i]
                    dof_j = columns[world, 0, j]
                    wp.atomic_add(matrix[world, wp.min(dof_i, dof_j)], wp.max(dof_i, dof_j), value)

    return _hessian_update_generated


class LiveHessianStage:
    def __init__(self, model, data, preamble, report):
        if (model.nv != 61 or model.nv_pad != SIZE or model.nmaxpyramid != 4 or not model.is_sparse
                or model.opt.solver != SolverType.NEWTON or model.opt.cone != ConeType.PYRAMIDAL
                or model.opt.integrator != IntegratorType.EULER):
            raise RuntimeError("Expected the sparse pyramidal SONIC 089 Hessian")

        self.deterministic = bool(model.opt.deterministic & DeterminismType.ATOMICS)
        group_block = model.block_dim.update_gradient_JTDAJ_sparse
        group_base = solver._JTDACJ_sparse(False, ConeType.PYRAMIDAL, 3, group_block, 0, False, False)
        update_base = solver._update_gradient_h_incremental_sparse(False)
        group_slots = solver._jtdaj_groups_per_world(data.nworld, data.njmax, group_base)
        update_slots = solver._jtdaj_groups_per_world(data.nworld, data.njmax, update_base)
        support = model.max_efc_J_rownnz
        entries_per_lane = ceil((support * (support + 1) // 2) / LANES)
        group_records = ceil(data.njmax / group_slots) * entries_per_lane if self.deterministic else 0
        update_records = ceil(data.njmax / update_slots) * entries_per_lane if self.deterministic else 0

        self.original = (
            solver._update_gradient_init_h_sparse(False),
            solver._JTDACJ_sparse(False, ConeType.PYRAMIDAL, 3, group_block, group_records, False, self.deterministic),
            solver._update_gradient_h_incremental_sparse(False, update_records, self.deterministic),
        )
        preamble = preamble.read_text()
        self.generated = seed_kernel(preamble), group_kernel(preamble, group_block, group_records), update_kernel(preamble, update_records)
        self.blocks = BLOCK, group_block, BLOCK
        self.dimensions = ((data.nworld, SIZE, SECTOR), (data.nworld, group_slots, LANES), (data.nworld, update_slots, LANES))
        self.grids = tuple(ceil(prod(dim) / block) for dim, block in zip(self.dimensions, self.blocks))
        prefixes = ("_update_gradient_init_h_sparse__", "_JTDACJ_sparse__", "_update_gradient_h_incremental_sparse__")
        for prefix, block, grid, kernel in zip(prefixes, self.blocks, self.grids, self.generated):
            matches = [item for item in report["kernel_launches"] if item["kernel"].startswith(prefix)]
            if not matches or any(item["blockX"] != block for item in matches):
                raise RuntimeError(f"Unexpected Warp block size for {prefix}")
            if data.nworld == report["worlds"] and any(item["gridX"] != grid for item in matches):
                raise RuntimeError(f"Unexpected Warp grid for {prefix}")
            wp.load_module(module=kernel.module, device=data.qvel.device, block_dim=block)

    def arguments(self, stage, kwargs):
        if kwargs["dim"] != self.dimensions[stage] or kwargs.get("block_dim", BLOCK) != self.blocks[stage]:
            raise RuntimeError("Unexpected Hessian launch")
        inputs = kwargs["inputs"]
        if stage == 0:
            inputs = [*inputs[:7], inputs[8]]
        elif stage == 1:
            inputs = [*inputs[4:13], *inputs[15:]]
        else:
            inputs = [*inputs[:6], *inputs[7:]]
        return dict(kwargs, inputs=inputs)

    @contextmanager
    def replace(self):
        original_launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel in self.original:
                stage = self.original.index(kernel)
                return original_launch(self.generated[stage], *args, **self.arguments(stage, kwargs))
            return original_launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


@lru_cache(maxsize=SIZE + 1)
def upper(width):
    return np.triu_indices(width)


def atomic_bound(inputs, index, before, active, actual, reference):
    """Bound the difference between two orderings of the same Float32 atomics."""
    group = index == 1
    counts = inputs[6 if group else 8].numpy()[active]
    u = np.finfo(np.float32).eps / 2
    gamma = counts[:, None] * u / (1 - counts[:, None] * u)
    # The absolute sum must include the seed and bound each rounded result.
    lower_bound = np.maximum(np.abs(before), np.maximum(np.abs(actual), np.abs(reference)) / (1 + gamma))
    error = np.abs(actual.astype(np.float64) - reference)
    bounds = 2 * gamma * lower_bound
    if np.all(error <= bounds):
        return 0

    inputs_cpu = [inputs[i].numpy()[active] for i in ((4, 5, 7, 8, 9, 10, 11, 12) if group else
                                                      (7, 0, 1, 2, 3, 4, 5))]
    if group:
        first, rows, widths, addresses, columns, jacobian, weights, states = inputs_cpu
    else:
        first, widths, addresses, columns, jacobian, weights, states = inputs_cpu

    upper_row, upper_column = upper(SIZE)
    atomic_checks = 0
    for world in np.flatnonzero(np.any(error > bounds, axis=1)):
        magnitude = np.zeros((SIZE, SIZE), dtype=np.float64)
        for slot in range(counts[world]):
            head = first[world, slot]
            width = widths[world, head]
            a, b = upper(width)
            columns_at_head = columns[world, 0, addresses[world, head] + np.arange(width)]
            members = np.arange(head, head + rows[world, slot]) if group else np.array([head])
            if group:
                members = members[states[world, members] == ConstraintState.QUADRATIC.value]
            left = jacobian[world, 0, addresses[world, members, None] + a].astype(np.float64)
            right = jacobian[world, 0, addresses[world, members, None] + b].astype(np.float64)
            contribution = np.abs(left * weights[world, members, None] * right).sum(axis=0)
            ca, cb = columns_at_head[a], columns_at_head[b]
            magnitude[np.minimum(ca, cb), np.maximum(ca, cb)] += contribution
        # At most four FMAs and an initial rounded product precede a group atomic.
        # The incremental contribution is two products. This covers both roundoffs.
        upper_bound = np.abs(before[world]) + magnitude[upper_row, upper_column] * (1 + 8 * u)
        limit = 2 * gamma[world] * upper_bound + counts[world] * np.finfo(np.float32).tiny
        if not np.all(error[world] <= limit):
            excess = np.max(error[world] - limit)
            raise AssertionError(f"Hessian stage {index} differs beyond atomic rounding for one world by {excess}")
        atomic_checks += 1
    return atomic_checks


def verify(preamble, report, model, worlds, deterministic):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    if deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    # Keep the actual solver inputs and inspect each matrix before the next graph operation.
    engine.opt.graph_conditional = False
    stage = LiveHessianStage(engine, data, preamble, report)
    original_launch = wp.launch
    row, column = upper(SIZE)
    launches, values, differences = [0] * 3, [0] * 3, [0] * 3
    max_abs_error, max_scaled_error = [0.0] * 3, [0.0] * 3
    cancellation_checks = [0] * 3
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.original:
            return original_launch(kernel, *args, **kwargs)
        index = stage.original.index(kernel)
        inputs = kwargs["inputs"]
        active = (inputs[-2].numpy() > 0) if index == 2 else ~inputs[8 if index == 0 else 15].numpy()
        if not active.any():
            return original_launch(kernel, *args, **kwargs)
        expected, = kwargs["outputs"]
        candidate = wp.clone(expected)
        before = candidate.numpy()[active][:, row, column] if index and not deterministic else None
        generated = stage.arguments(index, kwargs)
        original_launch(stage.generated[index], *args, **dict(generated, outputs=[candidate]))
        result = original_launch(kernel, *args, **kwargs)
        actual = candidate.numpy()[active][:, row, column]
        reference = expected.numpy()[active][:, row, column]
        launches[index] += 1
        values[index] += actual.size
        differences[index] += int(np.count_nonzero(actual.view(np.uint32) != reference.view(np.uint32)))
        error = np.abs(actual - reference)
        scale = np.maximum(1, np.abs(reference))
        max_abs_error[index] = max(max_abs_error[index], float(np.max(error)))
        max_scaled_error[index] = max(max_scaled_error[index], float(np.max(error / scale)))
        if index == 0 or deterministic:
            np.testing.assert_array_equal(actual.view(np.uint32), reference.view(np.uint32),
                                          err_msg=f"Hessian stage {index} after {launches[index]} launches")
        else:
            cancellation_checks[index] += atomic_bound(inputs, index, before, active, actual, reference)
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
    if not all(launches):
        raise RuntimeError(f"Expected all three Hessian stages, found {launches}")
    return dict(worlds=worlds, steps=STEPS, deterministic=deterministic, launches=launches,
                upper_values=values, bit_differences=differences, max_abs_error=max_abs_error,
                max_scaled_error=max_scaled_error, cancellation_checks=cancellation_checks,
                grids=stage.grids, blocks=stage.blocks)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--preamble", type=Path)
    parser.add_argument("--worlds", type=int)
    parser.add_argument("--deterministic", action="store_true")
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    worlds = report["worlds"] if args.worlds is None else args.worlds
    if worlds <= 0 or report["fixture"]["cuda_sm"] != 86:
        parser.error("Expected a positive batch size and the pinned sm86 report")
    with wp.ScopedDevice("cuda:0"):
        preamble = args.preamble if args.preamble is not None else emit_preamble(args)
        print(json.dumps(verify(preamble, report, load(args.xml.resolve()), worlds, args.deterministic)), flush=True)


if __name__ == "__main__":
    main()
