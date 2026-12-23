"""Replay the blocked Newton search on captured Hessians and gradients."""

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

from mujoco_warp._src import solver
import numpy as np
import warp as wp

from cuda_replay import ClockSolver, export_cuda, slot_range
from reference import check_gpu_versions

FIXTURE = "Agibot089BlockedNewton"


@wp.func
def skip_newton(
    world: int, done: wp.array[bool], changed: wp.array[int], skip_no_flip: bool,
) -> bool:
    return done[world] or (skip_no_flip and changed[world] == 0)


@wp.kernel(enable_backward=False)
def pack_newton(
    hessian: wp.array3d[float], gradient: wp.array2d[float], factor: wp.array3d[float],
    done: wp.array[bool], quadratic_changed: wp.array[int], state_changed: wp.array[int],
    allow_reuse: bool, skip_no_flip: bool, hessian_offset: int, gradient_offset: int, reuse_offset: int,
    params: wp.array2d[wp.float64],
):
    world, row, column = wp.tid()
    skip = skip_newton(world, done, state_changed, skip_no_flip)
    reuse = not skip and allow_reuse and quadratic_changed[world] == 0
    if row > column:
        value = float(0.0)
    elif skip:
        value = wp.where(row == column, 1.0, 0.0)
    elif reuse:
        value = factor[world, row, column]
    else:
        value = hessian[world, row, column]
    params[world, hessian_offset + row * hessian.shape[2] + column] = wp.float64(value)
    if row == 0:
        grad = float(0.0) if skip else gradient[world, column]
        params[world, gradient_offset + column] = wp.float64(grad)
        if column == 0:
            params[world, reuse_offset] = wp.float64(int(reuse))


@wp.kernel(enable_backward=False)
def publish_newton(
    params: wp.array2d[wp.float64], status: wp.array[int], done: wp.array[bool],
    state_changed: wp.array[int], skip_no_flip: bool, reuse_offset: int,
    factor_offset: int, direction_offset: int, squared_offset: int, decrement_offset: int,
    factor: wp.array3d[float], direction: wp.array2d[float], squared: wp.array[float], decrement: wp.array[float],
):
    world, row, column = wp.tid()
    if skip_newton(world, done, state_changed, skip_no_flip) or status[world] < 0:
        return
    if row <= column and params[world, reuse_offset] == wp.float64(0):
        factor[world, row, column] = wp.float32(params[world, factor_offset + row * factor.shape[2] + column])
    if row == 0 and column < direction.shape[1]:
        direction[world, column] = wp.float32(params[world, direction_offset + column])
    if row == 0 and column == 0:
        squared[world] = wp.float32(params[world, squared_offset])
        decrement[world] = wp.float32(params[world, decrement_offset])


class BlockedNewtonStage:
    """Substitute blocked factorization, cached solves, and the skip paths."""

    def __init__(self, model, data, cubin):
        if not model.is_sparse or (model.nv, model.nv_pad) != (61, 64):
            raise RuntimeError("Expected the SONIC 089 blocked Newton fixture")
        description = json.loads(cubin.with_name("layout.json").read_text())
        layout = description["layout"]
        starts = np.full((data.nworld, layout["p_scalars"]), np.nan, dtype=np.float64)
        self.clock = ClockSolver(cubin, FIXTURE, starts, description)
        self.offsets = tuple(layout["bindings"][name]["P"]["index"] for name in (
            "hessian", "gradient", "reuseFactor", "upper", "direction", "directionSquared", "decrement",
        ))
        wp.load_module(device=self.clock.p.device)

    @contextmanager
    def replace(self, model, data):
        calls = []
        hessian, gradient, reuse, factor, direction, squared, decrement = self.offsets
        params, status = self.clock.p, self.clock.status

        def dispatch(m, d, context, skip_unchanged=False, skip_noflip=False, compact=False):
            if m is not model or d is not data or compact:
                raise RuntimeError("Unexpected Newton factorization outside the SONIC 089 fixture")
            calls.append(skip_unchanged)
            wp.launch(
                pack_newton, dim=context.h.shape,
                inputs=[context.h, context.grad, context.hfactor, context.done, context.quad_changed_count,
                        context.state_changed_count, skip_unchanged, skip_noflip, hessian, gradient, reuse],
                outputs=[params],
            )
            self.clock.run()
            wp.launch(
                publish_newton, dim=context.h.shape,
                inputs=[params, status, context.done, context.state_changed_count, skip_noflip,
                        reuse, factor, direction, squared, decrement],
                outputs=[context.hfactor, context.search, context.search_dot, context.newton_decrement],
            )

        with patch.object(solver, "_cholesky_factorize_solve", dispatch):
            yield
        if calls.count(False) != 1 or True not in calls:
            raise RuntimeError("Expected initial and iterative Newton factorization nodes in the captured graph")


def compare(cubin, trace, description, reuse=False):
    layout = description["layout"]
    hessian = trace["initial_hfactor"] if reuse else trace["initial_h"]
    steps, padded, _ = hessian.shape
    inputs = np.full((steps, layout["p_scalars"]), np.nan, dtype=np.float64)
    inputs[:, slot_range(layout, "hessian", "P", padded * padded)] = hessian.reshape(steps, -1)
    inputs[:, slot_range(layout, "gradient", "P", padded)] = trace["initial_grad"]
    inputs[:, layout["bindings"]["reuseFactor"]["P"]["index"]] = reuse
    with wp.ScopedDevice("cuda:0"):
        replay = ClockSolver(cubin, FIXTURE, inputs, description, threads=1)
        try:
            replay.run()
            actual = replay.p.numpy().astype(np.float32)
            if (replay.status.numpy() < 0).any():
                raise RuntimeError("Generated blocked Newton replay failed")
        finally:
            replay.close()
    row, column = np.triu_indices(padded)
    width = trace["initial_search"].shape[1]
    outputs = {
        "factor": (
            actual[:, slot_range(layout, "upper", "P", padded * padded)].reshape(hessian.shape)[:, row, column],
            trace["initial_hfactor"][:, row, column],
        ),
        "search": (actual[:, slot_range(layout, "direction", "P", width)], trace["initial_search"]),
        "search_squared": (actual[:, layout["bindings"]["directionSquared"]["P"]["index"]], trace["initial_search_dot"]),
        "decrement": (actual[:, layout["bindings"]["decrement"]["P"]["index"]], trace["initial_newton_decrement"]),
    }
    metrics = {}
    for name, (got, expected) in outputs.items():
        if not np.isfinite(got).all() or not np.isfinite(expected).all():
            raise RuntimeError(f"Non-finite values in {name}")
        different = got.view(np.uint32) != expected.view(np.uint32)
        metrics[name] = {
            "scalars": got.size,
            "different_scalars": int(np.count_nonzero(different)),
            "max_absolute_error": float(np.max(np.abs(got.astype(np.float64) - expected))),
        }
    return metrics


def reuse_reference(trace):
    """Run the captured factor through the pinned Warp reuse branch with a different gradient."""
    steps, padded, _ = trace["initial_h"].shape
    coordinates = trace["initial_search"].shape[-1]
    gradient = np.roll(trace["initial_grad"], axis=0, shift=1)
    with wp.ScopedDevice("cuda:0"):
        gradients = wp.array(gradient[:, :, None], dtype=wp.float32)
        factor = wp.array(trace["initial_hfactor"], dtype=wp.float32)
        search = wp.empty((steps, coordinates, 1), dtype=wp.float32)
        squared = wp.empty(steps, dtype=wp.float32)
        decrement = wp.empty(steps, dtype=wp.float32)
        done = wp.zeros(steps, dtype=wp.bool)
        unchanged = wp.zeros(steps, dtype=wp.int32)
        changed = wp.ones(steps, dtype=wp.int32)
        wp.launch_tiled(
            solver._update_gradient_cholesky_blocked_skip_unchanged(16, padded, coordinates, True, False),
            dim=steps, block_dim=32,
            inputs=[unchanged, done, gradients, factor, unchanged, changed, factor],
            outputs=[search, squared, decrement],
        )
        return dict(trace, initial_grad=gradient, initial_search=search.numpy()[:, :, 0],
                    initial_search_dot=squared.numpy(), initial_newton_decrement=decrement.numpy())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("trace", type=Path, nargs="+")
    parser.add_argument("--nvcc", default="nvcc")
    parser.add_argument("--sm", type=int, default=86)
    parser.add_argument("--cubin", type=Path)
    args = parser.parse_args()
    check_gpu_versions()
    cubin = args.cubin
    if cubin is None:
        args.compiler = args.compiler.resolve()
        args.msl = args.msl.resolve()
        args.output = args.output.resolve()
        args.output.mkdir()
        cubin = export_cuda(
            args, Path(__file__).with_name(FIXTURE + ".mo"), "agibot-089-blocked-newton",
            {"layout.json": Path(__file__).with_name("layout.json.jinja").read_text()},
        )
    description = json.loads(cubin.with_name("layout.json").read_text())
    failed = False
    for path in args.trace:
        with np.load(path) as archive:
            trace = dict(archive)
        for mode, sample in (("factor", trace), ("reuse", reuse_reference(trace))):
            metrics = compare(cubin, sample, description, reuse=mode == "reuse")
            print(json.dumps(dict(trace=str(path), mode=mode, **metrics)), flush=True)
            failed |= any(stage["different_scalars"] for stage in metrics.values())
    if failed:
        raise SystemExit("Blocked Newton factorization or search failed bitwise comparison")


if __name__ == "__main__":
    main()
