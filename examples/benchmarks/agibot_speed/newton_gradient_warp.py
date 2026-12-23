"""Replay the sparse force transpose and Newton gradient lifecycle on SONIC 089."""

import argparse
from contextlib import contextmanager
import json
from math import ceil, prod
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import solver
from mujoco_warp._src.types import ConeType, DeterminismType, IntegratorType, OverflowType, SolverType
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators, resident_call_preamble
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089NewtonGradient"
BLOCK = 256
Vec4b = wp.types.vector(length=4, dtype=wp.bool)


def emit_preamble(args):
    real, boolean = ("real", []), ("boolean", [])
    signatures = (
        ("STEP", [("real", [3])], []),
        ("GRADIENT", [real] * 3, [2]),
        ("REUSE", [real] * 4, [3]),
        ("RECOVER", [real] * 4 + [boolean], []),
        ("DONE", [real] * 6, []),
    )
    generated, operators = emit_resident_operators(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-newton-gradient", "RMC_NEWTON", signatures,
    )
    path = generated / "newton_gradient.cuh"
    path.write_text(operators)
    return path


@wp.func_native(r"""
#ifdef RMC_NEWTON_WORK
    const void* inputs[] = {jacobian.c, force.c, active.c};
    float result;
    void* outputs[] = {&result};
    alignas(8) unsigned char workspace[RMC_NEWTON_WORK];
    return RMC_NEWTON_GROUP(inputs, outputs, nullptr, workspace) ? NAN : result;
#else
    return NAN;
#endif
""")
def group_force(jacobian: wp.vec4, force: wp.vec4, active: Vec4b) -> float:
    """Evaluate the packed row contribution with an earlier CUDA preamble."""


@wp.func_native(r"""
#ifdef RMC_NEWTON_STEP
    const float components[3] = {jacobian, force, partial};
    const void* inputs[] = {components};
    float result;
    void* outputs[] = {&result};
    return RMC_NEWTON_STEP(inputs, outputs, nullptr) ? NAN : result;
#else
    return NAN;
#endif
""")
def force_step(jacobian: float, force: float, partial: float) -> float:
    """Accumulate one row of the sparse force transpose."""


@wp.func_native(r"""
    const void* inputs[] = {&mass, &smooth, &constraint};
    wp::vec2 result;
    void* outputs[] = {result.c};
    RMC_NEWTON_FRAME
    return RMC_NEWTON_GRADIENT(inputs, outputs, nullptr RMC_NEWTON_FRAME_ARG) ? wp::vec2(NAN) : result;
""")
def gradient_value(mass: float, smooth: float, constraint: float) -> wp.vec2:
    """Form one gradient component and its square."""


@wp.func_native(r"""
    const void* inputs[] = {&scale, &gradient, &decrement, &alpha};
    wp::vec3 result;
    void* outputs[] = {result.c};
    RMC_NEWTON_FRAME
    return RMC_NEWTON_REUSE(inputs, outputs, nullptr RMC_NEWTON_FRAME_ARG) ? wp::vec3(NAN) : result;
""")
def reuse_gradient(scale: float, gradient: float, decrement: float, alpha: float) -> wp.vec3:
    """Rescale the resident Newton direction in an unchanged world."""


@wp.func_native(r"""
    const void* inputs[] = {&mass, &smooth, &gradient, &scale, &active};
    float result;
    void* outputs[] = {&result};
    RMC_NEWTON_FRAME
    return RMC_NEWTON_RECOVER(inputs, outputs, nullptr RMC_NEWTON_FRAME_ARG) ? NAN : result;
""")
def recover_force(mass: float, smooth: float, gradient: float, scale: float, active: bool) -> float:
    """Recover a force component independent of the most recent gradient rebuild."""


@wp.func_native(r"""
    const void* inputs[] = {&scale, &norm, &decrement, &improvement, &alpha, &tolerance};
    float result;
    void* outputs[] = {&result};
    RMC_NEWTON_FRAME
    return RMC_NEWTON_DONE(inputs, outputs, nullptr RMC_NEWTON_FRAME_ARG) ? NAN : result;
""")
def converged(scale: float, norm: float, decrement: float, improvement: float, alpha: float, tolerance: float) -> float:
    """Evaluate the four reference convergence criteria."""


def options(preamble, block=BLOCK, deterministic=False, records=0):
    result = {"enable_backward": False, "block_dim": block,
              "extra_build_options": wp.ModuleBuildOptions(
                  extra_cuda_preamble=resident_call_preamble(preamble, "RMC_NEWTON"))}
    if deterministic:
        result["deterministic"] = wp.DeterministicMode.RUN_TO_RUN
        if records:
            result["deterministic_max_records"] = records
    return result


# Launch and tile ownership follow MuJoCo Warp 4.1.0 solver.py.
# Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
def transpose_kernel(preamble, block, deterministic, records):
    resident = "#define RMC_NEWTON_STEP " in preamble
    @wp.kernel(module="unique", module_options=options(preamble, block, deterministic, records))
    def _force_transpose_generated(
        head: wp.array2d[int], group_width: wp.array2d[int], group_count: wp.array[int],
        row_width: wp.array2d[int], row_address: wp.array2d[int], column: wp.array3d[int],
        jacobian: wp.array3d[float], force: wp.array2d[float], capacity: int,
        changed: wp.array[int], done: wp.array[bool], generalized_force: wp.array2d[float],
    ):
        world, tid = wp.tid()
        if done[world] or changed[world] == 0:
            return

        count = wp.min(group_count[world], capacity)
        for start in range(0, count, wp.block_dim()):
            slot = start + tid
            first = int(0)
            rows = int(0)
            address = int(0)
            width = int(0)
            if slot < count:
                first = head[world, slot]
                rows = group_width[world, slot]
                address = row_address[world, first]
                for member in range(rows):
                    if force[world, first + member] != 0.0:
                        width = row_width[world, first]
                        break

            col_end = wp.tile_scan_inclusive(wp.tile(width))
            blocks = wp.tile(wp.vec3i(first, rows, address), preserve_type=True)

            total = col_end[wp.block_dim() - 1]
            owner = int(0)
            for entry in range(tid, total, wp.block_dim()):
                while col_end[owner] <= entry:
                    owner += 1
                col_start = int(0)
                if owner > 0:
                    col_start = col_end[owner - 1]
                stride = col_end[owner] - col_start
                group = blocks[owner]
                packed = group[2] + entry - col_start
                axis = column[world, 0, packed]
                if wp.static(resident):
                    partial = float(0.0)
                    for member in range(group[1]):
                        partial = force_step(jacobian[world, 0, packed + member * stride],
                                             force[world, group[0] + member], partial)
                else:
                    values = wp.vec4(0.0)
                    force_values = wp.vec4(0.0)
                    active = Vec4b(False)
                    for member in range(group[1]):
                        values[member] = jacobian[world, 0, packed + member * stride]
                        force_values[member] = force[world, group[0] + member]
                        active[member] = True
                    partial = group_force(values, force_values, active)
                wp.atomic_add(generalized_force[world], axis, partial)

    return _force_transpose_generated


def gradient_kernel(preamble, stable, deterministic):
    @wp.kernel(module="unique", module_options=options(preamble, deterministic=deterministic), grid_stride=False)
    def _gradient_generated(
        smooth: wp.array2d[float], force: wp.array2d[float], mass: wp.array2d[float],
        changed: wp.array[int], done: wp.array[bool], gradient: wp.array2d[float], norm: wp.array[float],
    ):
        world, axis = wp.tid()
        if done[world]:
            return
        if wp.static(stable):
            if changed[world] == 0:
                return
        result = gradient_value(mass[world, axis], smooth[world, axis], force[world, axis])
        gradient[world, axis] = result[0]
        wp.atomic_add(norm, world, result[1])

    return _gradient_generated


def reset_kernel(preamble, stable):
    @wp.kernel(module="unique", module_options=options(preamble), grid_stride=False)
    def _gradient_reset_generated(
        changed: wp.array[int], alpha: wp.array[float], done: wp.array[bool],
        norm: wp.array[float], decrement: wp.array[float], scale: wp.array[float], unchanged: wp.array[bool],
    ):
        world = wp.tid()
        unchanged[world] = done[world] or (wp.static(stable) and changed[world] == 0)
        if done[world]:
            return
        if wp.static(stable):
            if changed[world] == 0:
                result = reuse_gradient(scale[world], norm[world], decrement[world], alpha[world])
                scale[world] = result[0]
                norm[world] = result[1]
                decrement[world] = result[2]
                return
        norm[world] = 0.0
        decrement[world] = 0.0
        scale[world] = 1.0

    return _gradient_reset_generated


def finish_kernels(preamble, warn_iterations):
    @wp.kernel(module="unique", module_options=options(preamble))
    def _force_recovery_generated(
        active: wp.array[int], smooth: wp.array2d[float], mass: wp.array2d[float],
        gradient: wp.array2d[float], scale: wp.array[float], force: wp.array2d[float],
    ):
        world, axis = wp.tid()
        if active[world] == 0:
            force[world, axis] = 0.0
            return
        force[world, axis] = recover_force(mass[world, axis], smooth[world, axis], gradient[world, axis],
                                           scale[world], True)

    @wp.kernel(module="unique", module_options=options(preamble))
    def _convergence_generated(
        tolerance: wp.array[float], iterations: int,
        scale: wp.array[float], norm: wp.array[float], decrement: wp.array[float], improvement: wp.array[float],
        alpha: wp.array[float], done: wp.array[bool],
        iteration: wp.array[int], overflow: wp.array[int], remaining: wp.array[int], finished: wp.array[bool],
    ):
        world = wp.tid()
        if done[world]:
            return
        iteration[world] += 1
        result = converged(scale[world], norm[world], decrement[world], improvement[world], alpha[world],
                           tolerance[world % tolerance.shape[0]])
        reached_limit = iteration[world] == iterations
        if result == 1.0 or reached_limit:
            if result == 0.0 and reached_limit:
                if wp.static(warn_iterations):
                    wp.printf("solver iterations limit reached - please increase iterations beyond %u\n"
                              "To disable the print warning: m.opt.warn_overflow &= ~mjw.OverflowType.ITERATIONS (or = 0 for all)\n",
                              iterations)
                overflow[world] = overflow[world] | OverflowType.ITERATIONS.value
            finished[world] = True
            wp.atomic_add(remaining, 0, -1)

    return _force_recovery_generated, _convergence_generated


class NewtonGradientStage:
    def __init__(self, model, data, preamble, report):
        if (model.nv != 61 or not model.is_sparse or model.nmaxpyramid != 4
                or model.opt.solver != SolverType.NEWTON or model.opt.cone != ConeType.PYRAMIDAL
                or model.opt.integrator != IntegratorType.EULER):
            raise RuntimeError("Expected the sparse pyramidal SONIC 089 constraint solver")
        self.deterministic = bool(model.opt.deterministic & DeterminismType.ATOMICS)
        probe = solver._update_constraint_init_qfrc_constraint_blocks(False, 32, int(self.deterministic), self.deterministic)
        device = data.qacc.device
        block, _ = wp.get_suggested_block_size(probe, device)
        block = max(1, min(block, solver.efc_threads_per_world(data.nworld, data.njmax, device, probe, num_waves=1)))
        records = ceil(data.njmax / block) * model.max_efc_J_rownnz if self.deterministic else 0
        warn = int(model.opt.warn_overflow)
        self.original = (
            solver._update_constraint_init_qfrc_constraint_blocks(False, block, records, self.deterministic),
            solver._update_gradient_grad(False, self.deterministic),
            solver._update_gradient_grad(True, self.deterministic),
            solver._update_gradient_zero_grad_dot(False),
            solver._update_gradient_zero_grad_dot(True),
            solver._qfrc_constraint_from_grad,
            solver._solve_done(warn),
        )
        code = preamble.read_text()
        self.generated = (
            transpose_kernel(code, block, self.deterministic, records),
            gradient_kernel(code, False, self.deterministic),
            gradient_kernel(code, True, self.deterministic),
            reset_kernel(code, False),
            reset_kernel(code, True),
            *finish_kernels(code, bool(warn & OverflowType.ITERATIONS.value)),
        )
        world, axis = data.nworld, model.nv
        self.dims = ((world, block), (world, axis), (world, axis), world, world, (world, axis), world)
        self.blocks = (block,) + (BLOCK,) * (len(self.dims) - 1)
        self.grids = tuple(ceil(prod(dim if isinstance(dim, tuple) else (dim,)) / block)
                           for dim, block in zip(self.dims, self.blocks))
        prefixes = ("_update_constraint_init_qfrc_constraint_blocks__", "_update_gradient_grad__",
                    "_update_gradient_grad__", "_update_gradient_zero_grad_dot__",
                    "_update_gradient_zero_grad_dot__", "_qfrc_constraint_from_grad_", "_solve_done__")
        for name, block, grid, kernel in zip(prefixes, self.blocks, self.grids, self.generated):
            launch = next(item for item in report["kernel_launches"] if item["kernel"].startswith(name))
            if data.nworld == report["worlds"] and (block != launch["blockX"] or grid != launch["gridX"]):
                raise RuntimeError(f"Unexpected Warp deployment for {name}")
            wp.load_module(module=kernel.module, device=device, block_dim=block)

    def arguments(self, index, kwargs):
        if kwargs["dim"] != self.dims[index] or kwargs.get("block_dim", BLOCK) != self.blocks[index]:
            raise RuntimeError("Unexpected Newton gradient launch")
        if index == 0:
            inputs = kwargs["inputs"]
            return dict(kwargs, inputs=[*inputs[:8], *inputs[9:]])
        return kwargs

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


def transpose_atomic_bound(inputs, active, before, actual, expected):
    """Check the difference between two valid Float32 scatter orders."""
    u = np.finfo(np.float32).eps / 2
    count = np.minimum(inputs[2].numpy()[active], inputs[9])
    gamma = count[:, None] * u / (1 - count[:, None] * u)
    difference = np.abs(actual.astype(np.float64) - expected)
    lower_bound = np.maximum(np.abs(before), np.maximum(np.abs(actual), np.abs(expected)) / (1 + gamma))
    suspects = np.flatnonzero(np.any(difference > 2 * gamma * lower_bound, axis=1))
    if not len(suspects):
        return

    head, rows, _, widths, address, columns, jacobian, force = (item.numpy()[active] for item in inputs[:8])
    for world in suspects:
        magnitude = np.zeros(before.shape[1], dtype=np.float64)
        for group in range(count[world]):
            first = head[world, group]
            width = widths[world, first]
            members = first + np.arange(rows[world, group])
            packed = address[world, first] + np.arange(width)
            block_force = force[world, members, None].astype(np.float64)
            block_jacobian = jacobian[world, 0, packed[None, :] + width * np.arange(len(members))[:, None]]
            contribution = np.abs(block_force * block_jacobian).sum(axis=0)
            np.add.at(magnitude, columns[world, 0, packed], contribution)
        # Each group contributes at most four contracted row products before the atomic.
        bound = 2 * gamma[world] * (np.abs(before[world]) + magnitude * (1 + 6 * u))
        if not np.all(difference[world] <= bound + count[world] * np.finfo(np.float32).tiny):
            raise AssertionError("Force transpose differs beyond atomic rounding")


def verify(preamble, report, model, worlds, deterministic):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    if deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    engine.opt.graph_conditional = False
    stage = NewtonGradientStage(engine, data, preamble, report)
    original_launch = wp.launch
    launches, compared = [0] * len(stage.original), [0] * len(stage.original)
    max_abs = [0.0] * len(stage.original)
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.original:
            return original_launch(kernel, *args, **kwargs)
        index = stage.original.index(kernel)
        inputs = kwargs["inputs"]
        if index == 5:
            active = np.ones(worlds, dtype=bool)
        else:
            active = ~inputs[-1].numpy()
            if index in (0, 2):
                active &= inputs[-2].numpy() != 0
        if not active.any():
            return original_launch(kernel, *args, **kwargs)
        outputs = kwargs["outputs"]
        candidate = [wp.clone(output) for output in outputs]
        before = outputs[0].numpy()[active] if not deterministic and index == 0 else None
        original_launch(stage.generated[index], *args, **dict(stage.arguments(index, kwargs), outputs=candidate))
        result = original_launch(kernel, *args, **kwargs)
        launches[index] += 1
        for field, (ref, generated) in enumerate(zip(outputs, candidate)):
            expected, actual = ref.numpy(), generated.numpy()
            if expected.shape[0] == worlds and not (index == 6 and field == 2):
                expected, actual = expected[active], actual[active]
            compared[index] += actual.size
            if not deterministic and (index == 0 or index in (1, 2) and field == 1):
                max_abs[index] = max(max_abs[index], float(np.max(np.abs(actual - expected))))
                if index == 0:
                    transpose_atomic_bound(inputs, active, before, actual, expected)
                else:
                    u = np.finfo(np.float32).eps / 2
                    gamma = model.nv * u / (1 - model.nv * u)
                    bound = 2 * gamma * np.maximum(actual, expected) / (1 - gamma)
                    if not np.all(np.abs(actual.astype(np.float64) - expected) <= bound):
                        raise AssertionError("Gradient norm differs beyond atomic rounding")
            else:
                if actual.dtype == np.float32:
                    actual, expected = actual.view(np.uint32), expected.view(np.uint32)
                np.testing.assert_array_equal(actual, expected, err_msg=f"Newton gradient stage {index}, field {field}")
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
    if not all(launches):
        raise RuntimeError(f"Expected all Newton gradient stages, found {launches}")
    return dict(worlds=worlds, steps=STEPS, deterministic=deterministic, launches=launches,
                values=compared, max_abs_error=max_abs, grids=stage.grids, blocks=stage.blocks)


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
