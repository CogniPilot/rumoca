"""Replay applied and constraint wrenches on SONIC 089's GPU launch schedule."""

# SPDX-License-Identifier: Apache-2.0
# Launch and publication logic adapted from MuJoCo Warp 4.1.0, smooth.py and support.py.
# Copyright 2025 The Newton Developers.

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import smooth, support
from mujoco_warp._src.types import ConeType, DeterminismType, EqType, ObjType, vec5, vec12
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state

BLOCK = 256
OUTPUT_FIELDS = ("cfrc_ext",)


def emit_preamble(args):
    real = ("real", [])
    vec3 = ("real", [3])
    vec4 = ("real", [4])
    vec6 = ("real", [6])
    boolean = ("boolean", [])
    fixture = Path(__file__).with_name("Agibot089ExternalWrenches.mo")
    generated, operators = emit_resident_operators(
        args, fixture, "agibot-089-external-wrenches", "RMC_EXT",
        [("SHIFT", [vec6, vec3, boolean], [6]), ("PROJECT", [vec6, vec6], []),
         ("CONNECT", [vec3, vec3, vec4, vec3, vec3], [6]),
         ("CONTACT", [vec4, ("real", [2]), ("real", [3, 3]), real, boolean], [6])],
    )
    preamble = generated / "external_wrenches.cuh"
    preamble.write_text(operators + "\n")
    return preamble


@wp.func_native(r"""
    const void* inputs[] = {force_torque.c, offset.c, &subtract};
    wp::spatial_vector result;
    void* outputs[] = {result.c};
    if (RMC_EXT_SHIFT(inputs, outputs, nullptr) != 0) return wp::spatial_vector(NAN);
    return result;
""")
def shift_wrench(force_torque: wp.spatial_vector, offset: wp.vec3, subtract: bool) -> wp.spatial_vector:
    """Shift the wrench and reorder it into torque and force components."""


@wp.func_native(r"""
    const void* inputs[] = {axis.c, wrench.c};
    float result;
    void* outputs[] = {&result};
    if (RMC_EXT_PROJECT(inputs, outputs, nullptr) != 0) return NAN;
    return result;
""")
def generalized_wrench(axis: wp.spatial_vector, wrench: wp.spatial_vector) -> float:
    """Project a shifted wrench onto one generalized axis."""


@wp.func_native(r"""
    const float q[] = {orientation.x, orientation.y, orientation.z, orientation.w};
    const void* inputs[] = {force.c, position.c, q, anchor.c, center.c};
    wp::spatial_vector result;
    void* outputs[] = {result.c};
    if (RMC_EXT_CONNECT(inputs, outputs, nullptr) != 0) return wp::spatial_vector(NAN);
    return result;
""")
def connect_wrench(force: wp.vec3, position: wp.vec3, orientation: wp.quat,
                   anchor: wp.vec3, center: wp.vec3) -> wp.spatial_vector:
    """Transport a body-connect force from its anchor to its subtree center."""


@wp.func_native(r"""
    const void* inputs[] = {edges.c, friction.c, &frame.data[0][0], &adhesion, &active};
    wp::spatial_vector result;
    void* outputs[] = {result.c};
    if (RMC_EXT_CONTACT(inputs, outputs, nullptr) != 0) return wp::spatial_vector(NAN);
    return result;
""")
def contact_wrench(edges: wp.vec4, friction: wp.vec2, frame: wp.mat33, adhesion: float, active: bool) -> wp.spatial_vector:
    """Decode four pyramid edges and rotate the reconstructed wrench into the world frame."""


def applied_kernels(options, records):
    atomic = options
    if records:
        atomic = dict(options, deterministic=wp.DeterministicMode.RUN_TO_RUN, deterministic_max_records=records)

    @wp.kernel(module="unique", module_options=atomic)
    def _rumoca_apply_ft_scatter(
        root: wp.array[int], weld: wp.array[int], width: wp.array[int], first_axis: wp.array[int],
        axis_parent: wp.array[int], point: wp.array2d[wp.vec3], center: wp.array2d[wp.vec3],
        axes: wp.array2d[wp.spatial_vector], applied: wp.array2d[wp.spatial_vector], force: wp.array2d[float],
    ):
        world, body = wp.tid()
        wrench = applied[world, body]
        if wrench == wp.spatial_vector():
            return
        weld_id = weld[body]
        dofs = width[weld_id]
        if dofs == 0:
            return
        offset = point[world, body] - center[world, root[body]]
        shifted = shift_wrench(wrench, offset, False)
        dof = first_axis[weld_id] + dofs - 1
        while dof >= 0:
            value = generalized_wrench(axes[world, dof], shifted)
            wp.atomic_add(force[world], dof, value)
            dof = axis_parent[dof]

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_cfrc_ext(
        root: wp.array[int], applied: wp.array2d[wp.spatial_vector], point: wp.array2d[wp.vec3],
        center: wp.array2d[wp.vec3], external: wp.array2d[wp.spatial_vector],
    ):
        world, body = wp.tid()
        if body == 0:
            external[world, 0] = wp.spatial_vector()
        else:
            offset = center[world, root[body]] - point[world, body]
            external[world, body] = shift_wrench(applied[world, body], offset, True)

    return _rumoca_apply_ft_scatter, _rumoca_cfrc_ext


def constraint_kernels(options, deterministic):
    atomic = dict(options, deterministic=wp.DeterministicMode.RUN_TO_RUN) if deterministic else options

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_count_equality_constraints(
        equality_type: wp.array[int], rows: wp.array[int], equality_id: wp.array2d[int],
        connect: wp.array[int], weld: wp.array[int],
    ):
        world, row = wp.tid()
        if row >= rows[world]:
            return
        mode = equality_type[equality_id[world, row]]
        if mode == EqType.CONNECT.value:
            wp.atomic_add(connect, world, 1)
        elif mode == EqType.WELD.value:
            wp.atomic_add(weld, world, 1)

    @wp.kernel(module="unique", module_options=atomic)
    def _rumoca_cfrc_ext_equality(
        root: wp.array[int], object_1: wp.array[int], object_2: wp.array[int], equality: wp.array2d[vec12],
        body_position: wp.array2d[wp.vec3], body_orientation: wp.array2d[wp.quat], center: wp.array2d[wp.vec3],
        row_id: wp.array2d[int], force: wp.array2d[float], connect: wp.array[int], result: wp.array2d[wp.spatial_vector],
    ):
        world, index = wp.tid()
        if index >= connect[world] // 3:
            return
        row = 3 * index
        constraint = row_id[world, row]
        data = equality[world % equality.shape[0], constraint]
        load = wp.vec3(force[world, row], force[world, row + 1], force[world, row + 2])
        first = object_1[constraint]
        second = object_2[constraint]
        if first:
            anchor = wp.vec3(data[0], data[1], data[2])
            wrench = connect_wrench(load, body_position[world, first], body_orientation[world, first],
                                    anchor, center[world, root[first]])
            wp.atomic_add(result[world], first, wrench)
        if second:
            anchor = wp.vec3(data[3], data[4], data[5])
            wrench = connect_wrench(load, body_position[world, second], body_orientation[world, second],
                                    anchor, center[world, root[second]])
            wp.atomic_sub(result[world], second, wrench)

    @wp.kernel(module="unique", module_options=atomic)
    def _rumoca_cfrc_ext_contact(
        root: wp.array[int], geom_body: wp.array[int], center: wp.array2d[wp.vec3], position: wp.array[wp.vec3],
        frame: wp.array[wp.mat33], friction: wp.array[vec5], dimension: wp.array[int], geom: wp.array[wp.vec2i],
        row_address: wp.array2d[int], world_id: wp.array[int], adhesion: wp.array[float], force: wp.array2d[float],
        nacon: wp.array[int], result: wp.array2d[wp.spatial_vector],
    ):
        contact = wp.tid()
        if contact >= wp.min(nacon[0], dimension.shape[0]):
            return
        first = geom_body[geom[contact][0]]
        second = geom_body[geom[contact][1]]
        if first == 0 and second == 0:
            return
        world = world_id[contact]
        row = row_address[contact, 0]
        active = row >= 0
        edges = wp.vec4(0.0)
        pull = float(0.0)
        if active:
            edges = wp.vec4(force[world, row], force[world, row + 1], force[world, row + 2], force[world, row + 3])
            pull = adhesion[contact]
        mu = wp.vec2(friction[contact][0], friction[contact][1])
        wrench = contact_wrench(edges, mu, frame[contact], pull, active)
        point = position[contact]
        if first:
            wp.atomic_sub(result[world], first, shift_wrench(wrench, center[world, root[first]] - point, True))
        if second:
            wp.atomic_add(result[world], second, shift_wrench(wrench, center[world, root[second]] - point, True))

    return _rumoca_count_equality_constraints, _rumoca_cfrc_ext_equality, _rumoca_cfrc_ext_contact


def validate_fixture(model):
    if (
        (model.nbody, model.neq, model.npair) != (47, 6, 0) or model.opt.cone != ConeType.PYRAMIDAL
        or np.any(model.eq_type.numpy() != EqType.CONNECT) or np.any(model.eq_objtype.numpy() != ObjType.BODY)
        or np.any(model.geom_condim.numpy() != 3)
    ):
        raise RuntimeError("Expected SONIC 089's six body-connect equalities and 3D pyramidal contacts")


class ExternalWrenchStage:
    def __init__(self, model, data, preamble):
        validate_fixture(model)
        deterministic = bool(model.opt.deterministic & DeterminismType.ATOMICS)
        records = model.nv if deterministic else 0
        options = {
            "enable_backward": False,
            "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text()),
        }
        scatter, external = applied_kernels(options, records)
        count, equality, contact = constraint_kernels(options, deterministic)
        self.kernels = {
            support._apply_ft_scatter(records, deterministic): (scatter, (data.nworld, model.nbody), tuple(range(9))),
            smooth._cfrc_ext: (external, (data.nworld, model.nbody), tuple(range(4))),
            smooth._count_equality_constraints: (count, (data.nworld, data.njmax), (0, 1, 3)),
            smooth._cfrc_ext_equality(deterministic): (
                equality, (data.nworld, model.neq), (0, 2, 3, 5, 6, 7, 10, 11, 12, 13),
            ),
            smooth._cfrc_ext_contact(deterministic): (contact, (data.naconmax,), tuple(range(1, 14))),
        }
        for generated, _, _ in self.kernels.values():
            wp.load_module(module=generated.module, device=data.xpos.device, block_dim=BLOCK)

    def substitute(self, kernel, kwargs):
        generated, dim, inputs = self.kernels[kernel]
        if kwargs["dim"] != dim or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError(f"Unexpected external wrench launch for {kernel.key}")
        return generated, dict(kwargs, inputs=[kwargs["inputs"][index] for index in inputs])

    @contextmanager
    def replace(self):
        launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel in self.kernels:
                kernel, kwargs = self.substitute(kernel, kwargs)
            return launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


def sample_body_wrenches(data, rng):
    samples = np.zeros((*data.xfrc_applied.shape, 6), dtype=np.float32)
    active = samples[:, 1::5, :]
    active[:] = rng.uniform(-5, 5, active.shape)
    return wp.array(samples, dtype=wp.spatial_vector)


def verify(preamble, model, worlds):
    engine, data = gpu_data(model, self_contact_state(model), worlds)
    engine.opt.deterministic = DeterminismType.ALL
    engine.opt.graph_conditional = False
    stage = ExternalWrenchStage(engine, data, preamble)
    launch = wp.launch
    counts = dict.fromkeys((kernel.key for kernel in stage.kernels), 0)
    rng = np.random.default_rng(157)
    coverage = {"contact_wrenches": 0, "connect_wrenches": 0, "applied_dofs": 0}
    contact = smooth._cfrc_ext_contact(True)
    equality = smooth._cfrc_ext_equality(True)
    scatter = support._apply_ft_scatter(engine.nv, True)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.kernels:
            return launch(kernel, *args, **kwargs)
        generated, options = stage.substitute(kernel, kwargs)
        outputs = options["outputs"]
        scratch = [wp.clone(buffer) for buffer in outputs]
        prior = outputs[0].numpy() if kernel is scatter else None
        if kernel is contact:
            address, count = kwargs["inputs"][9], kwargs["inputs"][-1]
            coverage["contact_wrenches"] += int(np.count_nonzero(address.numpy()[:count.numpy()[0], 0] >= 0))
        if kernel is equality:
            coverage["connect_wrenches"] += int(kwargs["inputs"][-2].numpy().sum()) // 3
        launch(generated, *args, **dict(options, outputs=scratch))
        result = launch(kernel, *args, **kwargs)
        for stock, replacement in zip(outputs, scratch, strict=True):
            left, right = stock.numpy(), replacement.numpy()
            left_invalid = ~np.isfinite(left)
            right_invalid = ~np.isfinite(right)
            if left_invalid.any() or right_invalid.any():
                raise RuntimeError(
                    f"Step {step + 1} {kernel.key}: stock nonfinite={left_invalid.sum()} "
                    f"Rumoca nonfinite={right_invalid.sum()} "
                    f"stock overflow={np.unique(data.overflow.numpy(), return_counts=True)}"
                )
            np.testing.assert_array_equal(right.view(np.uint32), left.view(np.uint32), err_msg=kernel.key)
            counts[kernel.key] += right.size
        if prior is not None:
            coverage["applied_dofs"] += int(np.count_nonzero(outputs[0].numpy() != prior))
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
            if step % 4 == 0:
                # Compare force stages on each live state before the next integration.
                wp.copy(data.xfrc_applied, sample_body_wrenches(data, rng))
                projected = wp.zeros_like(data.qfrc_smooth)
                support.xfrc_accumulate(engine, data, projected)
                smooth.rne_postconstraint(engine, data)
                data.xfrc_applied.zero_()
    if not all(counts.values()) or not all(coverage.values()):
        raise RuntimeError(f"Incomplete external wrench coverage: launches={counts}, contributions={coverage}")
    return dict(worlds=worlds, steps=STEPS, threads=BLOCK, bit_exact_values=counts, **coverage)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--worlds", type=int, default=320)
    parser.add_argument("--preamble", type=Path)
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    if args.worlds < 1:
        parser.error("--worlds must be positive")
    check_gpu_versions()
    with wp.ScopedDevice("cuda:0"):
        preamble = args.preamble if args.preamble is not None else emit_preamble(args)
        print(json.dumps(verify(preamble, load(args.xml.resolve()), args.worlds)), flush=True)


if __name__ == "__main__":
    main()
