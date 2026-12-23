"""Replay the one-warp pyramidal Newton line search on resident SONIC 089 data."""

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import solver
from mujoco_warp._src.types import ConeType, DeterminismType, IntegratorType, OverflowType, SolverType, vec6
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089LineSearch"
BLOCK = 32
Vec7 = wp.types.vector(length=7, dtype=wp.float32)
Vec9 = wp.types.vector(length=9, dtype=wp.float32)
Vec11 = wp.types.vector(length=11, dtype=wp.float32)


def emit_preamble(args):
    real = "real"
    boolean = "boolean"
    signatures = (
        ("SMOOTH", [(real, [])] * 4 + [(real, [2])], [2]),
        ("EQUALITY", [(real, [])] * 3 + [(real, [2])], [2]),
        ("ROW", [(real, [])] * 5 + [(boolean, [])] * 2, [4]),
        ("ROW_TRIALS", [(real, [])] * 4 + [(real, [3]), (boolean, [])], [3, 3]),
        ("QUAD", [(real, [2]), (real, [])], [3]),
        ("FIRST", [(real, [2]), (real, [3])] + [(real, [])] * 7, [7]),
        ("TRIALS", [(real, [4])] * 2, [3]),
        ("BRACKET", [(real, [4]), (real, [4]), (real, [3]), (real, [3, 3])] + [(real, [])] * 3, [11]),
        ("ADVANCE", [(real, [])] * 3, [1]),
    )
    generated, code = emit_resident_operators(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-line-search", "RMC_LINE", signatures,
    )
    code += (
        "\n#define RMC_LINE_EVAL(function, result, ...) \\\n"
        "    const void* inputs[] = {__VA_ARGS__}; \\\n"
        "    void* outputs[] = {result}; \\\n"
        "    const int failed = function(inputs, outputs, nullptr RMC_TYPED_SAME);\n"
    )
    path = generated / "line_search.cuh"
    path.write_text(code)
    return path


@wp.func_native(r"""
    wp::vec2 value;
    RMC_LINE_EVAL(RMC_LINE_SMOOTH, value.c, &mass, &smooth, &direction, &mass_direction, sum.c);
    return failed ? wp::vec2(NAN) : value;
""")
def smooth_term(mass: float, smooth: float, direction: float, mass_direction: float, sum: wp.vec2) -> wp.vec2:
    """Accumulate a smooth degree of freedom's quadratic terms."""


@wp.func_native(r"""
    wp::vec2 value;
    RMC_LINE_EVAL(RMC_LINE_EQUALITY, value.c, &residual, &direction, &weight, sum.c);
    return failed ? wp::vec2(NAN) : value;
""")
def equality_term(residual: float, direction: float, weight: float, sum: wp.vec2) -> wp.vec2:
    """Accumulate an equality row's quadratic terms."""


@wp.func_native(r"""
    wp::vec4 value;
    RMC_LINE_EVAL(RMC_LINE_ROW, value.c, &residual, &direction, &weight, &loss, &alpha, &friction, &bracket);
    return failed ? wp::vec4(NAN) : value;
""")
def row_point(residual: float, direction: float, weight: float, loss: float, alpha: float,
              friction: bool, bracket: bool) -> wp.vec4:
    """Evaluate a unilateral or dry-friction row at a trial step."""


@wp.func_native(r"""
#ifdef RMC_LINE_ROW_TRIALS
    wp::vec_t<9, float> value;
    RMC_LINE_EVAL(RMC_LINE_ROW_TRIALS, value.c, &residual, &direction, &weight, &loss, alpha.c, &friction);
    return failed ? wp::vec_t<9, float>(NAN) : value;
#else
    return wp::vec_t<9, float>(NAN);
#endif
""")
def row_trials(residual: float, direction: float, weight: float, loss: float, alpha: wp.vec3,
               friction: bool) -> Vec9:
    """Evaluate the bracket points with common row terms."""


@wp.func_native(r"""
    wp::vec3 value;
    RMC_LINE_EVAL(RMC_LINE_QUAD, value.c, gauss.c, &alpha);
    return failed ? wp::vec3(NAN) : value;
""")
def quad_point(gauss: wp.vec2, alpha: float) -> wp.vec3:
    """Evaluate the smooth and equality polynomial."""


@wp.func_native(r"""
    wp::vec_t<7, float> value;
    RMC_LINE_EVAL(RMC_LINE_FIRST, value.c, gauss.c, point.c, &row_cost, &scale, &decrement,
                  &search_dot, &inertia, &tolerance, &line_tolerance);
    return failed ? wp::vec_t<7, float>(NAN) : value;
""")
def first_trial(gauss: wp.vec2, point: wp.vec3, row_cost: float, scale: float, decrement: float,
                search_dot: float, inertia: float, tolerance: float, line_tolerance: float) -> Vec7:
    """Test the initial Newton step and calculate the noise thresholds."""


@wp.func_native(r"""
    wp::vec3 value;
    RMC_LINE_EVAL(RMC_LINE_TRIALS, value.c, left.c, right.c);
    return failed ? wp::vec3(NAN) : value;
""")
def next_trials(left: wp.vec4, right: wp.vec4) -> wp.vec3:
    """Choose the two Newton candidates and the midpoint of the bracket."""


@wp.func_native(r"""
    const float points[9] = {a[0], a[1], a[2], b[0], b[1], b[2], c[0], c[1], c[2]};
    wp::vec_t<11, float> value;
    RMC_LINE_EVAL(RMC_LINE_BRACKET, value.c, left.c, right.c, trial.c, points, &tolerance, &alpha, &improvement);
    return failed ? wp::vec_t<11, float>(NAN) : value;
""")
def advance_bracket(left: wp.vec4, right: wp.vec4, trial: wp.vec3, a: wp.vec3, b: wp.vec3, c: wp.vec3,
                    tolerance: float, alpha: float, improvement: float) -> Vec11:
    """Accept a trial or update both bounds in reference order."""


@wp.func_native(r"""
    float value;
    RMC_LINE_EVAL(RMC_LINE_ADVANCE, &value, &alpha, &direction, &current);
    return failed ? NAN : value;
""")
def along_ray(alpha: float, direction: float, current: float) -> float:
    """Advance one resident coordinate by the chosen step."""


# Tile reductions, launch and publication follow MuJoCo Warp 4.1.0 solver.py.
# Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
def line_search_kernel(preamble, iterations, warn):
    shared_trials = "#define RMC_LINE_ROW_TRIALS " in preamble
    options = {"fast_math": True, "enable_backward": False,
               "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble)}

    @wp.kernel(module="unique", module_options=options, grid_stride=True)
    def _line_search_generated(
        nv: int, tolerance: wp.array[float], line_tolerance: wp.array[float],
        ne: wp.array[int], nf: wp.array[int], nefc: wp.array[int], smooth: wp.array2d[float],
        diagonal: wp.array2d[float], frictionloss: wp.array2d[float], capacity: int,
        inertia: wp.array[float], scale: wp.array[float], decrement: wp.array[float],
        residual: wp.array2d[float], search: wp.array2d[float], search_dot: wp.array[float],
        mv: wp.array2d[float], jv: wp.array2d[float], done: wp.array[bool],
        qacc: wp.array2d[float], ma: wp.array2d[float], overflow: wp.array[int], next_residual: wp.array2d[float],
        improvement_out: wp.array[float], alpha_out: wp.array[float], exhausted: wp.array[bool],
    ):
        world, tid = wp.tid()
        if done[world]:
            return
        rows = wp.min(nefc[world], capacity)
        equalities = wp.min(rows, ne[world])
        friction_end = equalities + nf[world]
        gauss = wp.vec2(0.0)
        for axis in range(tid, nv, wp.block_dim()):
            gauss = smooth_term(ma[world, axis], smooth[world, axis], search[world, axis], mv[world, axis], gauss)
        for row in range(tid, equalities, wp.block_dim()):
            gauss = equality_term(residual[world, row], jv[world, row], diagonal[world, row], gauss)

        initial_alpha = scale[world]
        row_sum = wp.vec4(0.0)
        for row in range(equalities + tid, rows, wp.block_dim()):
            is_friction = row < friction_end
            loss = frictionloss[world, row] if is_friction else 0.0
            row_sum += row_point(residual[world, row], jv[world, row], diagonal[world, row], loss,
                                 initial_alpha, is_friction, False)

        packed = vec6(gauss[0], gauss[1], row_sum[0], row_sum[1], row_sum[2], row_sum[3])
        first_sum = wp.tile_reduce(wp.add, wp.tile(packed, preserve_type=True))[0]
        gauss = wp.vec2(first_sum[0], first_sum[1])
        initial = quad_point(gauss, initial_alpha) + wp.vec3(first_sum[2], first_sum[3], first_sum[4])
        decision = first_trial(gauss, initial, first_sum[5], initial_alpha, decrement[world], search_dot[world],
                               inertia[world], tolerance[world % tolerance.shape[0]],
                               line_tolerance[world % line_tolerance.shape[0]])
        alpha = decision[4]
        improvement = decision[5]
        converged = decision[6] == 1.0

        if not converged:
            zero = wp.vec4(0.0, decision[0], decision[1], 0.0)
            first = wp.vec4(initial[0], initial[1], initial[2], initial_alpha)
            less = initial[1] < decision[0]
            left = wp.where(less, first, zero)
            right = wp.where(less, zero, first)
            for _ in range(wp.static(iterations)):
                trial = next_trials(left, right)
                lo = wp.vec3(0.0)
                hi = wp.vec3(0.0)
                mid = wp.vec3(0.0)
                for row in range(equalities + tid, rows, wp.block_dim()):
                    is_friction = row < friction_end
                    loss = frictionloss[world, row] if is_friction else 0.0
                    s = residual[world, row]
                    d = jv[world, row]
                    weight = diagonal[world, row]
                    if wp.static(shared_trials):
                        terms = row_trials(s, d, weight, loss, trial, is_friction)
                        lo += wp.vec3(terms[0], terms[1], terms[2])
                        hi += wp.vec3(terms[3], terms[4], terms[5])
                        mid += wp.vec3(terms[6], terms[7], terms[8])
                    else:
                        row_lo = row_point(s, d, weight, loss, trial[0], is_friction, True)
                        row_hi = row_point(s, d, weight, loss, trial[1], is_friction, True)
                        row_mid = row_point(s, d, weight, loss, trial[2], is_friction, True)
                        lo += wp.vec3(row_lo[0], row_lo[1], row_lo[2])
                        hi += wp.vec3(row_hi[0], row_hi[1], row_hi[2])
                        mid += wp.vec3(row_mid[0], row_mid[1], row_mid[2])
                combined = wp.mat33(lo[0], hi[0], mid[0], lo[1], hi[1], mid[1], lo[2], hi[2], mid[2])
                reduced = wp.tile_reduce(wp.add, wp.tile(combined, preserve_type=True))[0]
                a = quad_point(gauss, trial[0]) + wp.vec3(reduced[0, 0], reduced[1, 0], reduced[2, 0])
                b = quad_point(gauss, trial[1]) + wp.vec3(reduced[0, 1], reduced[1, 1], reduced[2, 1])
                c = quad_point(gauss, trial[2]) + wp.vec3(reduced[0, 2], reduced[1, 2], reduced[2, 2])
                updated = advance_bracket(left, right, trial, a, b, c, decision[2], alpha, improvement)
                left = wp.vec4(updated[0], updated[1], updated[2], updated[3])
                right = wp.vec4(updated[4], updated[5], updated[6], updated[7])
                alpha = updated[8]
                improvement = updated[9]
                if updated[10] == 1.0:
                    converged = True
                    break

        for axis in range(tid, nv, wp.block_dim()):
            qacc[world, axis] = along_ray(alpha, search[world, axis], qacc[world, axis])
            ma[world, axis] = along_ray(alpha, mv[world, axis], ma[world, axis])
        for row in range(tid, rows, wp.block_dim()):
            next_residual[world, row] = along_ray(alpha, jv[world, row], next_residual[world, row])
        if tid == 0:
            improvement_out[world] = improvement
            alpha_out[world] = alpha
            exhausted[world] = wp.abs(alpha) < decision[3]
            if not converged:
                if wp.static(warn):
                    wp.printf("linesearch iterations limit reached - please increase ls_iterations beyond %u\n"
                              "To disable the print warning: m.opt.warn_overflow &= ~mjw.OverflowType.LS_ITERATIONS (or = 0 for all)\n",
                              wp.static(iterations))
                wp.atomic_or(overflow, world, OverflowType.LS_ITERATIONS.value)

    return _line_search_generated


class LineSearchStage:
    def __init__(self, model, data, preamble, report):
        if (model.nv != 61 or model.block_dim.linesearch_iterative != BLOCK or not model.is_sparse
                or model.opt.solver != SolverType.NEWTON or model.opt.cone != ConeType.PYRAMIDAL
                or model.opt.integrator != IntegratorType.EULER):
            raise RuntimeError("Expected the one-warp SONIC 089 Newton line search")
        warn = int(model.opt.warn_overflow)
        iterations = model.opt.ls_iterations
        self.original = solver._linesearch_iterative_kernel(iterations, ConeType.PYRAMIDAL, False, True,
                                                            True, warn, False, False, True)
        self.generated = line_search_kernel(preamble.read_text(), iterations, bool(warn & OverflowType.LS_ITERATIONS.value))
        self.worlds = data.nworld
        launch = next(item for item in report["kernel_launches"] if item["kernel"].startswith("_linesearch_iterative_kernel__"))
        if launch["blockX"] != BLOCK or report["worlds"] != launch["gridX"]:
            raise RuntimeError("Unexpected line search deployment")
        wp.load_module(module=self.generated.module, device=data.qacc.device, block_dim=BLOCK)

    def arguments(self, kwargs):
        if kwargs["dim"] != self.worlds or kwargs["block_dim"] != BLOCK:
            raise RuntimeError("Unexpected line search launch")
        inputs = kwargs["inputs"]
        outputs = kwargs["outputs"]
        retained_inputs = (0, 1, 2, 4, 5, 6, 7, 17, 18, 19, 21, 22, 23, 25, 26, 27, 28, 29, 31)
        retained_outputs = (0, 3, 4, 5, 8, 9, 10)
        return dict(kwargs, inputs=[inputs[i] for i in retained_inputs], outputs=[outputs[i] for i in retained_outputs])

    @contextmanager
    def replace(self):
        original_launch = wp.launch_tiled

        def dispatch(kernel, *args, **kwargs):
            if kernel is self.original:
                return original_launch(self.generated, *args, **self.arguments(kwargs))
            return original_launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch_tiled", dispatch):
            yield


def verify(preamble, report, model, worlds, deterministic):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    if deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    engine.opt.graph_conditional = False
    stage = LineSearchStage(engine, data, preamble, report)
    original_launch = wp.launch_tiled
    launches = 0
    compared = [0] * 7
    bracketed_world_steps = 0
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        nonlocal launches, bracketed_world_steps
        if kernel is not stage.original:
            return original_launch(kernel, *args, **kwargs)
        original_inputs = kwargs["inputs"]
        active = ~original_inputs[-1].numpy()
        if not active.any():
            return original_launch(kernel, *args, **kwargs)
        generated = stage.arguments(kwargs)
        expected = generated["outputs"]
        candidate = [wp.clone(output) for output in expected]
        original_launch(stage.generated, *args, **dict(generated, outputs=candidate))
        result = original_launch(kernel, *args, **kwargs)
        launches += 1
        row_mask = np.arange(data.njmax)[None, :] < original_inputs[6].numpy()[active, None]
        alpha = expected[5].numpy()[active]
        scale = original_inputs[22].numpy()[active]
        bracketed_world_steps += int(np.count_nonzero((alpha != 0) & (alpha != scale)))
        for field, (out, ref) in enumerate(zip(candidate, expected)):
            test, wanted = out.numpy()[active], ref.numpy()[active]
            if field == 3:
                test, wanted = test[row_mask], wanted[row_mask]
            compared[field] += len(test.reshape(-1))
            if test.dtype == np.float32:
                test, wanted = test.view(np.uint32), wanted.view(np.uint32)
            np.testing.assert_array_equal(test, wanted, err_msg=f"Line search field {field}, launch {launches}")
        return result

    with patch.object(wp, "launch_tiled", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
    if not launches or not bracketed_world_steps:
        raise RuntimeError("Expected the driven rollout to exercise bracket trials")
    resources = wp.get_cuda_kernel_properties(stage.generated, device=data.qacc.device, block_dim=BLOCK)
    return dict(worlds=worlds, deterministic=deterministic, steps=STEPS, active_launches=launches,
                bit_exact_values=compared, accepted_bracketed_steps=bracketed_world_steps,
                blocks=worlds, threads=BLOCK, resources=resources)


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
