"""Replay the generated force and state on the pinned sparse Newton rows."""

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import solver
from mujoco_warp._src.types import ConeType, ConstraintState, DeterminismType, IntegratorType, SolverType
import numpy as np
import warp as wp

from cuda_replay import emit_cuda
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089ConstraintForce"
PREFIX = "_update_constraint_efc__"
BLOCK = 256


def emit_preamble(args):
    args.output = args.output.resolve()
    args.output.mkdir()
    generated = emit_cuda(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-constraint-force",
        {"constraint_force.json": '{"owners": {{ typed_pure_calls.owners|tojson }}, '
                                  '"workspace": {{ solve_blocks.lanes.workspace.lane_bytes }}}'},
    )
    metadata = json.loads((generated / "constraint_force.json").read_text())
    real = {"kind": "real", "profile": {"format": "binary32"}}
    boolean = {"kind": "boolean"}
    owner, = [candidate for candidate in metadata["owners"]
              if [(arg["scalar"], arg["dimensions"]) for arg in candidate["inputs"]]
              == [(real, [])] * 3 + [(boolean, [])] * 2
              and len(candidate["outputs"]) == 1
              and candidate["outputs"][0]["value_type"]["dimensions"] == [2]
              and candidate["outputs"][0]["value_type"]["scalar"] == real]
    preamble = generated / "constraint_force.cuh"
    preamble.write_text(
        "namespace agibot_constraint_force {\n" + (generated / (FIXTURE + "_ode.cu")).read_text() + "\n}\n"
        + f'#define RMC_CONSTRAINT_FORCE agibot_constraint_force::rumoca_pure_{owner["id"]}\n'
        + f'#define RMC_CONSTRAINT_WORK {metadata["workspace"]}u\n',
    )
    return preamble


@wp.func_native(r"""
    const void* inputs[] = {&residual, &diagonal, &loss, &equality, &friction};
    wp::vec2 result;
    void* outputs[] = {result.c};
    alignas(8) unsigned char workspace[RMC_CONSTRAINT_WORK];
    if (RMC_CONSTRAINT_FORCE(inputs, outputs, nullptr, workspace))
        return wp::vec2(NAN, -1.0);
    return result;
""")
def generated_force(residual: float, diagonal: float, loss: float, equality: bool, friction: bool) -> wp.vec2:
    """Evaluate the row force and region code."""


def force_kernel(preamble, track, deterministic):
    options = {"enable_backward": False, "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble)}
    if deterministic:
        options.update(deterministic=wp.DeterministicMode.RUN_TO_RUN, deterministic_max_records=2)

    # State publications follow MuJoCo Warp 4.1.0 solver.py.
    # Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
    @wp.kernel(module="unique", module_options=options, grid_stride=False)
    def _constraint_force_generated(
        ne: wp.array[int], nf: wp.array[int], nefc: wp.array[int],
        diagonal: wp.array2d[float], frictionloss: wp.array2d[float], max_rows: int, stride: int,
        residual: wp.array2d[float], exhausted: wp.array[bool], done: wp.array[bool],
        force: wp.array2d[float], state: wp.array2d[int], changed_ids: wp.array2d[int],
        changed_quadratic: wp.array[int], changed_state: wp.array[int],
    ):
        world, tid = wp.tid()
        if done[world]:
            return
        equalities = ne[world]
        friction_rows = nf[world]
        changes = int(0)
        if wp.static(track):
            if tid == 0 and exhausted[world]:
                changes = 1

        for row in range(tid, wp.min(nefc[world], max_rows), stride):
            before = int(0)
            if wp.static(track):
                before = state[world, row]
            is_equality = row < equalities
            is_friction = not is_equality and row < equalities + friction_rows
            loss = frictionloss[world, row] if is_friction else 0.0
            result = generated_force(residual[world, row], diagonal[world, row], loss, is_equality, is_friction)
            after = int(result[1])
            force[world, row] = result[0]
            state[world, row] = after
            if wp.static(track):
                if (before == ConstraintState.QUADRATIC.value) != (after == ConstraintState.QUADRATIC.value):
                    changed_ids[world, wp.atomic_add(changed_quadratic, world, 1)] = row
                if before != after:
                    changes += 1

        if wp.static(track):
            if changes:
                wp.atomic_add(changed_state, world, changes)

    return _constraint_force_generated


class ConstraintForceStage:
    def __init__(self, model, data, preamble, report):
        if (model.opt.solver != SolverType.NEWTON or model.opt.cone != ConeType.PYRAMIDAL
                or model.opt.integrator != IntegratorType.EULER or not model.is_sparse or model.nv != 61):
            raise RuntimeError("Expected SONIC 089's Euler sparse pyramidal Newton solver")
        deterministic = bool(model.opt.deterministic & DeterminismType.ATOMICS)
        self.original = tuple(solver._update_constraint_efc(track, False, False, deterministic) for track in (False, True))
        self.generated = tuple(force_kernel(preamble.read_text(), track, deterministic) for track in (False, True))
        self.nworld = data.nworld
        self.strides = tuple(
            data.njmax if deterministic else solver.efc_threads_per_world(data.nworld, data.njmax, data.qacc.device, kernel)
            for kernel in self.original
        )
        launches = [item for item in report["kernel_launches"] if item["kernel"].startswith(PREFIX)]
        if not launches or any(item["blockX"] != BLOCK for item in launches):
            raise RuntimeError("Unexpected Warp force update block size")
        if not deterministic and data.nworld == report["worlds"]:
            actual_grids = {(data.nworld * stride + BLOCK - 1) // BLOCK for stride in self.strides}
            if actual_grids != {item["gridX"] for item in launches}:
                raise RuntimeError("Unexpected Warp force update grid")
        for kernel in self.generated:
            wp.load_module(module=kernel.module, device=data.qvel.device, block_dim=BLOCK)

    def arguments(self, stage, kwargs):
        if kwargs["dim"] != (self.nworld, self.strides[stage]) or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError("Unexpected sparse force update launch")
        inputs = kwargs["inputs"]
        return dict(kwargs, inputs=[*inputs[1:4], *inputs[9:]], outputs=kwargs["outputs"][:5])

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


def compare_outputs(world, row, updates, expected, actual):
    force = actual[0].numpy()[world, row]
    state = actual[1].numpy()[world, row]
    np.testing.assert_array_equal(force.view(np.uint32), expected[0].numpy()[world, row].view(np.uint32))
    np.testing.assert_array_equal(state, expected[1].numpy()[world, row])
    if updates:
        for counter in (3, 4):
            np.testing.assert_array_equal(actual[counter].numpy(), expected[counter].numpy())
        counts = expected[3].numpy()
        # Changes from independent atomic reservations can be listed in either order.
        a, b = actual[2].numpy(), expected[2].numpy()
        for wid in np.flatnonzero(counts):
            count = counts[wid]
            np.testing.assert_array_equal(np.sort(a[wid, :count]), np.sort(b[wid, :count]))
    return np.bincount(state, minlength=4)


def probe_invalid_residuals(engine, data):
    # Probe both NaN signs and both zeros in each scalar constraint class.
    context = solver.create_solver_context(engine, data, inplace_cholesky=True)
    data.ne.fill_(4)
    data.nf.fill_(4)
    data.nefc.fill_(12)
    data.efc.type.zero_()
    data.efc.D.fill_(1.5)
    data.efc.frictionloss.fill_(0.5)
    context.done.zero_()
    residuals = np.zeros(context.Jaref.shape, dtype=np.float32)
    bits = [0x7fffffff, 0xffffffff, 0, 0x80000000]
    residuals.view(np.uint32)[:, :12] = bits * 3
    wp.copy(context.Jaref, wp.array(residuals))
    solver._update_efc_force(engine, data, context)


def verify(preamble, report, model, worlds):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    # Inspect every active iteration before its resident operands are reused.
    engine.opt.graph_conditional = False
    stage = ConstraintForceStage(engine, data, preamble, report)
    original_launch = wp.launch
    counts = np.zeros((2, 4), dtype=np.int64)
    calls = [0, 0]
    row_slots = np.arange(data.njmax)
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.original:
            return original_launch(kernel, *args, **kwargs)
        index = stage.original.index(kernel)
        inputs = kwargs["inputs"]
        active = (~inputs[-1].numpy())[:, None] & (row_slots[None, :] < inputs[3].numpy()[:, None])
        world, row = np.nonzero(active)
        if not len(row):
            return original_launch(kernel, *args, **kwargs)
        generated = stage.arguments(index, kwargs)
        outputs = generated["outputs"]
        candidate = [wp.clone(output) for output in outputs]
        original_launch(stage.generated[index], *args, **dict(generated, outputs=candidate))
        result = original_launch(kernel, *args, **kwargs)
        counts[index] += compare_outputs(world, row, index == 1, outputs, candidate)
        calls[index] += 1
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
    if not all(calls) or not counts.sum(axis=0).all():
        raise RuntimeError(f"Expected both launches and all four scalar regions, found {calls}, {counts}")
    results = dict(worlds=worlds, steps=STEPS, active_launches=calls.copy(), region_counts=counts.tolist(),
                   threads=BLOCK, grids=[(worlds * stride + BLOCK - 1) // BLOCK for stride in stage.strides])
    rows_before_probe = int(counts[0].sum())
    with patch.object(wp, "launch", dispatch):
        probe_invalid_residuals(engine, data)
    results["invalid_residual_probe_rows"] = int(counts[0].sum()) - rows_before_probe
    if results["invalid_residual_probe_rows"] != 12 * worlds:
        raise RuntimeError("Expected 12 signed-NaN and signed-zero probe rows per world")
    return results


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
    if worlds <= 0 or report["fixture"]["cuda_sm"] != 86:
        parser.error("Expected a positive batch size and the pinned sm86 report")
    with wp.ScopedDevice("cuda:0"):
        preamble = args.preamble if args.preamble is not None else emit_preamble(args)
        print(json.dumps(verify(preamble, report, load(args.xml.resolve()), worlds)), flush=True)


if __name__ == "__main__":
    main()
