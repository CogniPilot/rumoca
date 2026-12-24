"""Validate and deploy SONIC 089's generated FP32 motor and smooth force operations."""

# SPDX-License-Identifier: Apache-2.0
# Launch and publication logic adapted from MuJoCo Warp 4.1.0, smooth.py and forward.py.
# Copyright 2025 The Newton Developers.

import argparse
from contextlib import contextmanager
from inspect import signature
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import forward, smooth
from mujoco_warp._src.types import (
    BiasType, DeterminismType, DynType, EnableBit, GainType, IntegratorType, JointType, TrnType, vec10,
)
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

BLOCK = 256
MOTORS = 31
# Warp 1.20.1 reserves one counter record per syntactic atomic site.
# The stock transmission has eight sites across all transmission types.
TRANSMISSION_COUNTER_RECORDS = 8
OUTPUT_FIELDS = (
    "actuator_length", "moment_rownnz", "moment_rowadr", "moment_colind", "actuator_moment",
    "actuator_velocity", "actuator_force", "qfrc_actuator", "qfrc_smooth",
)


def emit_preamble(args):
    scalar = ("real", [])
    boolean = ("boolean", [])
    signatures = [
        ("PRODUCT", [scalar] * 2, []),
        ("ACCUMULATE", [scalar] * 3, []),
        ("JOINT_FORCE", [scalar, scalar, ("real", [2]), boolean, boolean], []),
        ("SMOOTH", [scalar] * 4, []),
    ]
    fixture = Path(__file__).with_name("Agibot089Actuation.mo")
    generated, operators = emit_resident_operators(args, fixture, "agibot-089-actuation", "RMC_MOTOR", signatures)
    preamble = generated / "actuation.cuh"
    preamble.write_text(operators + "\n")
    return preamble


@wp.func_native(r"""
    const void* inputs[] = {&coefficient, &value};
    float result;
    void* outputs[] = {&result};

    if (RMC_MOTOR_PRODUCT(inputs, outputs, nullptr) != 0) return NAN;
    return result;
""")
def motor_product(coefficient: float, value: float) -> float:
    """Multiply position or actuator force by the transmission moment."""


@wp.func_native(r"""
    const void* inputs[] = {&coefficient, &value, &prior};
    float result;
    void* outputs[] = {&result};

    if (RMC_MOTOR_ACCUMULATE(inputs, outputs, nullptr) != 0) return NAN;
    return result;
""")
def motor_accumulate(coefficient: float, value: float, prior: float) -> float:
    """Accumulate a moment-weighted velocity or evaluate the fixed motor gain."""


@wp.func_native(r"""
    const void* inputs[] = {&actuator, &gravity, bounds.c, &compensate, &limited};
    float result;
    void* outputs[] = {&result};

    if (RMC_MOTOR_JOINT_FORCE(inputs, outputs, nullptr) != 0) return NAN;
    return result;
""")
def joint_force(actuator: float, gravity: float, bounds: wp.vec2, compensate: bool, limited: bool) -> float:
    """Apply joint-level gravity compensation and force limits."""


@wp.func_native(r"""
    const void* inputs[] = {&passive, &bias, &actuator, &applied};
    float result;
    void* outputs[] = {&result};

    if (RMC_MOTOR_SMOOTH(inputs, outputs, nullptr) != 0) return NAN;
    return result;
""")
def smooth_force(passive: float, bias: float, actuator: float, applied: float) -> float:
    """Combine the generalized force terms in the reference order."""


def transmission_kernel(options, deterministic):
    if deterministic:
        options = dict(options, deterministic=wp.DeterministicMode.RUN_TO_RUN,
                       deterministic_max_records=TRANSMISSION_COUNTER_RECORDS)

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_transmission(
        jnt_qposadr: wp.array[int], jnt_dofadr: wp.array[int], actuator_trnid: wp.array[wp.vec2i],
        gear: wp.array2d[wp.spatial_vector], qpos: wp.array2d[float], nnz: wp.array[int],
        length: wp.array2d[float], rownnz: wp.array2d[int], rowadr: wp.array2d[int],
        colind: wp.array2d[int], moment: wp.array2d[float],
    ):
        world, actuator = wp.tid()
        joint = actuator_trnid[actuator][0]
        ratio = gear[world % gear.shape[0], actuator][0]
        length[world, actuator] = motor_product(qpos[world, jnt_qposadr[joint]], ratio)
        rownnz[world, actuator] = 1
        address = wp.atomic_add(nnz, world, 1)
        rowadr[world, actuator] = address
        colind[world, address] = jnt_dofadr[joint]
        moment[world, address] = ratio

    return _rumoca_transmission


def actuator_kernel(options, scatter, deterministic_records):
    if scatter and deterministic_records:
        options = dict(options, deterministic=wp.DeterministicMode.RUN_TO_RUN,
                       deterministic_max_records=deterministic_records)

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_actuator_sparse_row(
        rownnz: wp.array2d[int], rowadr: wp.array2d[int], colind: wp.array2d[int], moment: wp.array2d[float],
        coordinate: wp.array2d[float], result: wp.array2d[float],
    ):
        world, actuator = wp.tid()
        velocity = float(0.0)
        for i in range(rownnz[world, actuator]):
            address = rowadr[world, actuator] + i
            column = colind[world, address]
            ratio = moment[world, address]
            if wp.static(scatter):
                force = motor_product(ratio, coordinate[world, actuator])
                wp.atomic_add(result[world], column, force)
            else:
                velocity = motor_accumulate(ratio, coordinate[world, column], velocity)
        if wp.static(not scatter):
            result[world, actuator] = velocity

    return _rumoca_actuator_sparse_row


def force_kernels(options):
    @wp.kernel(module="unique", module_options=options)
    def _rumoca_actuator_force(
        ctrladr: wp.array[int], gainprm: wp.array2d[vec10],
        ctrl: wp.array2d[float], force: wp.array2d[float],
    ):
        world, actuator = wp.tid()
        gain = gainprm[world % gainprm.shape[0], actuator][0]
        force[world, actuator] = motor_accumulate(gain, ctrl[world, ctrladr[actuator]], 0.0)

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_joint_force(
        limited: wp.array[bool], compensate: wp.array[int], bounds: wp.array2d[wp.vec2], dof_jntid: wp.array[int],
        gravity: wp.array2d[float], force: wp.array2d[float], gravity_enabled: bool, result: wp.array2d[float],
    ):
        world, dof = wp.tid()
        joint = dof_jntid[dof]
        result[world, dof] = joint_force(
            force[world, dof], gravity[world, dof], bounds[world % bounds.shape[0], joint],
            gravity_enabled and compensate[joint] != 0, limited[joint],
        )

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_smooth_force(
        applied: wp.array2d[float], bias: wp.array2d[float], passive: wp.array2d[float],
        actuator: wp.array2d[float], result: wp.array2d[float],
    ):
        world, dof = wp.tid()
        result[world, dof] = smooth_force(passive[world, dof], bias[world, dof], actuator[world, dof], applied[world, dof])

    return _rumoca_actuator_force, _rumoca_joint_force, _rumoca_smooth_force


def validate_fixture(model, data):
    if (
        (model.nv, model.nactuator, model.nu) != (61, MOTORS, MOTORS)
        or (model.na, model.ntendon, model.nhistory) != (0, 0, 0)
        or model.opt.integrator != IntegratorType.EULER
        or model.opt.enableflags & EnableBit.SLEEP
        or model.callback.act_dyn or model.callback.act_gain or model.callback.act_bias
        or data.actuator_moment.shape != (data.nworld, MOTORS)
    ):
        raise RuntimeError("Expected SONIC 089's stateless Euler motor layout")
    selectors = (
        (model.actuator_trntype, TrnType.JOINT), (model.actuator_dyntype, DynType.NONE),
        (model.actuator_gaintype, GainType.FIXED), (model.actuator_biastype, BiasType.NONE),
        (model.actuator_ctrlnum, 1), (model.actuator_ctrllimited, False), (model.actuator_forcelimited, False),
    )
    joints = model.actuator_trnid.numpy()[:, 0]
    if any(np.any(values.numpy() != expected) for values, expected in selectors) or (
        len(np.unique(joints)) != MOTORS or np.any(model.jnt_type.numpy()[joints] != JointType.HINGE)
    ):
        raise RuntimeError("Expected one direct force motor per actuated hinge")


class ActuationStage:
    def __init__(self, model, data, preamble):
        validate_fixture(model, data)
        self.dim = (data.nworld, MOTORS)
        self.dof_dim = (data.nworld, model.nv)
        deterministic = bool(model.opt.deterministic & DeterminismType.ATOMICS)
        records = model.nv if deterministic else 0
        options = {
            "enable_backward": False,
            "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text()),
        }
        actuator, joint, total = force_kernels(options)
        transmission = smooth._transmission(deterministic)
        self.kernels = {
            transmission: (
                transmission_kernel(options, deterministic),
                ("jnt_qposadr", "jnt_dofadr", "actuator_trnid", "actuator_gear", "qpos_in", "moment_nnz"),
                (0, 1, 2, 3, 4), self.dim,
            ),
            forward._actuator_velocity: (
                actuator_kernel(options, False, 0),
                ("moment_rownnz_in", "moment_rowadr_in", "moment_colind_in", "actuator_moment_in", "qvel_in"),
                (0,), self.dim,
            ),
            forward._actuator_force: (
                actuator, ("actuator_ctrladr", "actuator_gainprm", "ctrl_in"), (1,), self.dim,
            ),
            forward._qfrc_actuator(records, deterministic): (
                actuator_kernel(options, True, records),
                ("moment_rownnz_in", "moment_rowadr_in", "moment_colind_in", "actuator_moment_in", "actuator_force_in"),
                (0,), self.dim,
            ),
            forward._qfrc_actuator_gravcomp_limits: (
                joint,
                ("jnt_actfrclimited", "jnt_actgravcomp", "jnt_actfrcrange", "dof_jntid", "qfrc_gravcomp_in",
                 "qfrc_actuator_in", "gravity_enabled"),
                (0,), self.dof_dim,
            ),
            forward._qfrc_smooth(False): (
                total, ("qfrc_applied_in", "qfrc_bias_in", "qfrc_passive_in", "qfrc_actuator_in"),
                (0,), self.dof_dim,
            ),
        }
        self.inputs = {}
        for original, (generated, parameters, _, _) in self.kernels.items():
            names = list(signature(original.func).parameters)
            self.inputs[original] = tuple(names.index(name) for name in parameters)
            wp.load_module(module=generated.module, device=data.qvel.device, block_dim=BLOCK)

    def substitute(self, kernel, kwargs):
        generated, _, outputs, dim = self.kernels[kernel]
        if kwargs["dim"] != dim or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError(f"Unexpected motor launch geometry for {kernel.key}")
        return generated, dict(kwargs, inputs=[kwargs["inputs"][index] for index in self.inputs[kernel]],
                               outputs=[kwargs["outputs"][index] for index in outputs])

    @contextmanager
    def replace(self):
        launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel in self.kernels:
                kernel, kwargs = self.substitute(kernel, kwargs)
            return launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


def compare_outputs(original, candidate, transmission, deterministic):
    expected = [value.numpy() for value in original]
    actual = [value.numpy() for value in candidate]
    if transmission and not deterministic:
        # Default atomic reservations can reorder the storage of entire rows.
        for layout in (actual, expected):
            address = layout[2]
            np.testing.assert_array_equal(np.sort(address, axis=1), np.broadcast_to(np.arange(MOTORS), address.shape))
            layout[2] = np.sort(address, axis=1)
            layout[3] = np.take_along_axis(layout[3], address, axis=1)
            layout[4] = np.take_along_axis(layout[4], address, axis=1)
    for left, right in zip(expected, actual, strict=True):
        if not np.isfinite(right).all():
            raise RuntimeError("Nonfinite result in generated actuation operation")
        np.testing.assert_array_equal(left.view(np.uint32), right.view(np.uint32))
    return sum(value.size for value in actual)


def verify(preamble, model, worlds, deterministic):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    engine.opt.graph_conditional = False
    engine.opt.deterministic = DeterminismType.ALL if deterministic else DeterminismType.NONE
    stage = ActuationStage(engine, data, preamble)
    launch = wp.launch
    counts = dict.fromkeys((kernel.key for kernel in stage.kernels), 0)
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.kernels:
            return launch(kernel, *args, **kwargs)
        generated, options = stage.substitute(kernel, kwargs)
        inputs = options["inputs"].copy()
        outputs = options["outputs"]
        scratch = [wp.clone(output) for output in outputs]
        transmission = kernel is smooth._transmission(deterministic)
        if transmission:
            inputs[-1] = wp.clone(inputs[-1])
        launch(generated, *args, **dict(options, inputs=inputs, outputs=scratch))
        result = launch(kernel, *args, **kwargs)
        counts[kernel.key] += compare_outputs(outputs, scratch, transmission, deterministic)
        if transmission:
            counts[kernel.key] += compare_outputs([options["inputs"][-1]], [inputs[-1]], False, deterministic)
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                control = rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)
                control[0, :2] = [0.0, -0.0]
                wp.copy(data.ctrl, wp.array(control))
            mjw.step(engine, data)

        # Exercise the limited and unrestricted joints without integrating an extreme state.
        control = rng.uniform(400, 640, data.ctrl.shape).astype(np.float32)
        control *= rng.choice(np.array([-1, 1], dtype=np.float32), size=control.shape)
        wp.copy(data.ctrl, wp.array(control))
        forward.fwd_actuation(engine, data)
    dof = model.jnt_dofadr[model.actuator_trnid[:, 0]]
    limits = model.jnt_actfrclimited[model.actuator_trnid[:, 0]]
    force = data.qfrc_actuator.numpy()[:, dof]
    clipped = force[:, limits] != control[:, limits]
    lower, upper = model.jnt_actfrcrange[model.actuator_trnid[limits, 0]].astype(np.float32).T
    np.testing.assert_array_equal(force[:, limits], np.clip(control[:, limits], lower, upper))
    np.testing.assert_array_equal(force[:, ~limits], control[:, ~limits])
    if not all(counts.values()) or not clipped.all() or not (control[:, limits] < 0).any() or not (control[:, limits] > 0).any():
        raise RuntimeError("Expected all six operations and clipping at both joint limits")
    return dict(worlds=worlds, steps=STEPS, deterministic=deterministic, block=BLOCK,
                bit_exact_values=counts, clipped_motor_forces=int(clipped.sum()))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--worlds", type=int, default=320)
    parser.add_argument("--deterministic", action="store_true")
    parser.add_argument("--preamble", type=Path)
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    if args.worlds < 1:
        parser.error("--worlds must be positive")
    check_gpu_versions()
    with wp.ScopedDevice("cuda:0"):
        preamble = args.preamble if args.preamble is not None else emit_preamble(args)
        print(json.dumps(verify(preamble, load(args.xml.resolve()), args.worlds, args.deterministic)), flush=True)


if __name__ == "__main__":
    main()
