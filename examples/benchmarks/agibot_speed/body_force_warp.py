"""Replay the generated spatial dynamics and passive forces for SONIC 089."""

# SPDX-License-Identifier: Apache-2.0
# Launch and publication logic adapted from MuJoCo Warp 4.1.0, smooth.py and passive.py.
# Copyright 2025 The Newton Developers.

import argparse
from contextlib import contextmanager
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import passive, smooth
from mujoco_warp._src.types import DisableBit, EnableBit, JointType, vec10
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state

BLOCK = 256
OUTPUT_FIELDS = (
    "cvel", "cdof_dot", "cacc", "cfrc_int", "qfrc_bias",
    "qfrc_spring", "qfrc_damper", "qfrc_gravcomp", "qfrc_passive",
)


def emit_preamble(args):
    real = ("real", [])
    boolean = ("boolean", [])
    vec3 = ("real", [3])
    vec6 = ("real", [6])
    fixture = Path(__file__).with_name("Agibot089BodyForces.mo")
    generated, vector_ops = emit_resident_operators(
        args, fixture, "agibot-089-body-forces", "RMC_BODY",
        [("WORLD_ACCEL", [vec3], [6]), ("ACCUMULATE", [vec6, vec6, real], [6]),
         ("DERIVATIVE", [vec6, vec6, boolean], [6]), ("WRENCH", [("real", [10]), vec6, vec6, vec6, boolean], [6]),
         ("SUM_WRENCH", [("real", [2, 6])], [6]), ("PROJECTION", [vec6, vec6], []),
         ("DAMPER", [real, real, ("real", [2]), boolean], []),
         ("GRAVITY", [vec6, vec3, vec3, vec3, real, real, boolean], []),
         ("PASSIVE", [real, real, real, boolean], [])],
    )
    preamble = generated / "body_force.cuh"
    preamble.write_text(vector_ops + "\n")
    return preamble


@wp.func_native(r"""
    const void* inputs[] = {gravity.c};
    wp::spatial_vector result;
    void* outputs[] = {result.c};
    if (RMC_BODY_WORLD_ACCEL(inputs, outputs, nullptr) != 0)
        return wp::spatial_vector(NAN);
    return result;
""")
def root_acceleration(gravity: wp.vec3) -> wp.spatial_vector:
    """Initialize the acceleration of the world body."""


@wp.func_native(r"""
    const void* inputs[] = {prior.c, axis.c, &rate};
    wp::spatial_vector result;
    void* outputs[] = {result.c};
    if (RMC_BODY_ACCUMULATE(inputs, outputs, nullptr) != 0)
        return wp::spatial_vector(NAN);
    return result;
""")
def accumulate_axis(prior: wp.spatial_vector, axis: wp.spatial_vector, rate: float) -> wp.spatial_vector:
    """Advance a spatial vector by a motion axis scaled by the given rate."""


@wp.func_native(r"""
    const void* inputs[] = {velocity.c, axis.c, &rotating};
    wp::spatial_vector result;
    void* outputs[] = {result.c};
    if (RMC_BODY_DERIVATIVE(inputs, outputs, nullptr) != 0)
        return wp::spatial_vector(NAN);
    return result;
""")
def differentiate_axis(velocity: wp.spatial_vector, axis: wp.spatial_vector, rotating: bool) -> wp.spatial_vector:
    """Apply the motion cross product or publish a fixed translation derivative."""


@wp.func_native(r"""
    const void* inputs[] = {inertia.c, velocity.c, acceleration.c, external.c, &subtract_external};
    wp::spatial_vector result;
    void* outputs[] = {result.c};
    if (RMC_BODY_WRENCH(inputs, outputs, nullptr) != 0)
        return wp::spatial_vector(NAN);
    return result;
""")
def body_wrench(inertia: vec10, velocity: wp.spatial_vector, acceleration: wp.spatial_vector,
                external: wp.spatial_vector, subtract_external: bool) -> wp.spatial_vector:
    """Evaluate the Newton–Euler wrench in the body centroid frame used by Warp."""


@wp.func_native(r"""
    float pair[12];
    memcpy(pair, prior.c, sizeof(prior.c));
    memcpy(pair + 6, term.c, sizeof(term.c));
    const void* inputs[] = {pair};
    wp::spatial_vector result;
    void* outputs[] = {result.c};
    if (RMC_BODY_SUM_WRENCH(inputs, outputs, nullptr) != 0)
        return wp::spatial_vector(NAN);
    return result;
""")
def sum_wrench(prior: wp.spatial_vector, term: wp.spatial_vector) -> wp.spatial_vector:
    """Sum two wrenches in subtree order."""


@wp.func_native(r"""
    const void* inputs[] = {axis.c, wrench.c};
    float result;
    void* outputs[] = {&result};
    if (RMC_BODY_PROJECTION(inputs, outputs, nullptr) != 0) return NAN;
    return result;
""")
def project_wrench(axis: wp.spatial_vector, wrench: wp.spatial_vector) -> float:
    """Project an ordered subtree wrench onto an axis."""


@wp.func_native(r"""
    const void* inputs[] = {&speed, &damping, polynomial.c, &enabled};
    float result;
    void* outputs[] = {&result};
    if (RMC_BODY_DAMPER(inputs, outputs, nullptr) != 0) return NAN;
    return result;
""")
def damper_force(speed: float, damping: float, polynomial: wp.vec2, enabled: bool) -> float:
    """Compute the generalized viscous force of one degree of freedom."""


@wp.func_native(r"""
    const void* inputs[] = {axis.c, point.c, origin.c, gravity.c, &mass, &compensation, &ancestor};
    float result;
    void* outputs[] = {&result};
    if (RMC_BODY_GRAVITY(inputs, outputs, nullptr) != 0) return NAN;
    return result;
""")
def gravity_force(axis: wp.spatial_vector, point: wp.vec3, origin: wp.vec3, gravity: wp.vec3,
                  mass: float, compensation: float, ancestor: bool) -> float:
    """Project one body's compensating force onto a generalized axis."""


@wp.func_native(r"""
    const void* inputs[] = {&spring, &damper, &gravity, &enabled};
    float result;
    void* outputs[] = {&result};
    if (RMC_BODY_PASSIVE(inputs, outputs, nullptr) != 0) return NAN;
    return result;
""")
def passive_force(spring: float, damper: float, gravity: float, enabled: bool) -> float:
    """Accumulate the passive-force terms active in the SONIC 089 fixture."""


def motion_kernels(options):
    @wp.kernel(module="unique", module_options=options)
    def _rumoca_comvel_root(velocity: wp.array2d[wp.spatial_vector]):
        world, component = wp.tid()
        velocity[world, 0][component] = 0.0

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_comvel_branch(
        joint_counts: wp.array[int], first_joint: wp.array[int], first_dof: wp.array[int], joint_type: wp.array[int],
        branches: wp.array[int], branch_start: wp.array[int], rate: wp.array2d[float], axis: wp.array2d[wp.spatial_vector],
        velocity: wp.array2d[wp.spatial_vector], derivative: wp.array2d[wp.spatial_vector],
    ):
        world, branch = wp.tid()
        current = wp.spatial_vector()
        for index in range(branch_start[branch], branch_start[branch + 1]):
            body = branches[index]
            dof = first_dof[body]
            for joint in range(first_joint[body], first_joint[body] + joint_counts[body]):
                kind = joint_type[joint]
                if kind == JointType.FREE.value:
                    for translation in range(3):
                        current = accumulate_axis(current, axis[world, dof + translation], rate[world, dof + translation])
                        derivative[world, dof + translation] = wp.spatial_vector()
                    dof += 3
                width = int(3) if kind == JointType.FREE.value or kind == JointType.BALL.value else int(1)
                for coordinate in range(width):
                    derivative[world, dof + coordinate] = differentiate_axis(current, axis[world, dof + coordinate], True)
                for coordinate in range(width):
                    current = accumulate_axis(current, axis[world, dof + coordinate], rate[world, dof + coordinate])
                dof += width
            velocity[world, body] = current

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_cacc_world(gravity: wp.array[wp.vec3], acceleration: wp.array2d[wp.spatial_vector]):
        world = wp.tid()
        acceleration[world, 0] = root_acceleration(gravity[world % gravity.shape[0]])

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_cacc_branch(
        parent: wp.array[int], widths: wp.array[int], first_dof: wp.array[int], branches: wp.array[int],
        branch_start: wp.array[int], rate: wp.array2d[float], axis_accel: wp.array2d[float],
        axis: wp.array2d[wp.spatial_vector], derivative: wp.array2d[wp.spatial_vector], include_qacc: bool,
        acceleration: wp.array2d[wp.spatial_vector],
    ):
        world, branch = wp.tid()
        start = branch_start[branch]
        current = acceleration[world, parent[branches[start]]]
        for index in range(start, branch_start[branch + 1]):
            body = branches[index]
            dof = first_dof[body]
            for coordinate in range(dof, dof + widths[body]):
                current = accumulate_axis(current, derivative[world, coordinate], rate[world, coordinate])
                if include_qacc:
                    current = accumulate_axis(current, axis[world, coordinate], axis_accel[world, coordinate])
            acceleration[world, body] = current

    return _rumoca_comvel_root, _rumoca_comvel_branch, _rumoca_cacc_world, _rumoca_cacc_branch


def wrench_kernels(options):
    @wp.kernel(module="unique", module_options=options)
    def _rumoca_cfrc(
        inertia: wp.array2d[vec10], velocity: wp.array2d[wp.spatial_vector], acceleration: wp.array2d[wp.spatial_vector],
        external: wp.array2d[wp.spatial_vector], subtract_external: bool, wrench: wp.array2d[wp.spatial_vector],
    ):
        world, body = wp.tid()
        if body == 0:
            wrench[world, body] = wp.spatial_vector()
            return
        external_wrench = wp.spatial_vector()
        if subtract_external:
            external_wrench = external[world, body]
        wrench[world, body] = body_wrench(
            inertia[world, body], velocity[world, body], acceleration[world, body], external_wrench, subtract_external,
        )

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_cfrc_subtree(
        subtree_size: wp.array[int], wrench: wp.array2d[wp.spatial_vector], subtree: wp.array2d[wp.spatial_vector],
    ):
        world, body = wp.tid()
        if body == 0:
            return
        current = wrench[world, body]
        for descendant in range(body + 1, body + subtree_size[body]):
            current = sum_wrench(current, wrench[world, descendant])
        subtree[world, body] = current

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_cfrc_world(
        bodies: int, subtree_size: wp.array[int], subtree: wp.array2d[wp.spatial_vector],
        result: wp.array2d[wp.spatial_vector],
    ):
        world = wp.tid()
        current = wp.spatial_vector()
        root = int(1)
        while root < bodies:
            current = sum_wrench(current, subtree[world, root])
            root += subtree_size[root]
        result[world, 0] = current

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_qfrc_bias(
        dof_body: wp.array[int], axis: wp.array2d[wp.spatial_vector], wrench: wp.array2d[wp.spatial_vector],
        bias: wp.array2d[float],
    ):
        world, dof = wp.tid()
        bias[world, dof] = project_wrench(axis[world, dof], wrench[world, dof_body[dof]])

    return _rumoca_cfrc, _rumoca_cfrc_subtree, _rumoca_cfrc_world, _rumoca_qfrc_bias


def passive_kernels(options, gravity_enabled):
    @wp.kernel(module="unique", module_options=options)
    def _rumoca_joint_damper(
        flags: int, joint_type: wp.array[int], first_axis: wp.array[int], damping: wp.array2d[float],
        polynomial: wp.array2d[wp.vec2], velocity: wp.array2d[float], spring: wp.array2d[float], damper: wp.array2d[float],
    ):
        world, joint = wp.tid()
        kind = joint_type[joint]
        width = int(1)
        if kind == JointType.FREE.value:
            width = 6
        elif kind == JointType.BALL.value:
            width = 3
        enabled = (flags & DisableBit.DAMPER.value) == 0
        for offset in range(width):
            dof = first_axis[joint] + offset
            spring[world, dof] = 0.0
            damper[world, dof] = damper_force(
                velocity[world, dof], damping[world % damping.shape[0], dof],
                polynomial[world % polynomial.shape[0], dof], enabled,
            )

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_gravity_compensation(
        gravity: wp.array[wp.vec3], body_root: wp.array[int], mass: wp.array2d[float], compensation: wp.array2d[float],
        axis_body: wp.array[int], subtree_size: wp.array[int], is_ancestor: wp.array2d[int], center: wp.array2d[wp.vec3],
        subtree_center: wp.array2d[wp.vec3], axis: wp.array2d[wp.spatial_vector], result: wp.array2d[float],
    ):
        world, dof = wp.tid()
        body = axis_body[dof]
        current = float(0.0)
        for descendant in range(body, body + subtree_size[body]):
            fraction = compensation[world % compensation.shape[0], descendant]
            if fraction != 0.0:
                current += gravity_force(
                    axis[world, dof], center[world, descendant], subtree_center[world, body_root[descendant]],
                    gravity[world % gravity.shape[0]], mass[world % mass.shape[0], descendant],
                    fraction, is_ancestor[descendant, dof] != 0,
                )
        result[world, dof] = current

    @wp.kernel(module="unique", module_options=options)
    def _rumoca_passive_force(
        joint_actgravcomp: wp.array[int], dof_joint: wp.array[int], spring: wp.array2d[float],
        damper: wp.array2d[float], gravity: wp.array2d[float], result: wp.array2d[float],
    ):
        world, dof = wp.tid()
        compensate = wp.static(gravity_enabled) and joint_actgravcomp[dof_joint[dof]] == 0
        result[world, dof] = passive_force(spring[world, dof], damper[world, dof], gravity[world, dof], compensate)

    return _rumoca_joint_damper, _rumoca_gravity_compensation, _rumoca_passive_force


def validate_fixture(model):
    fields = (model.jnt_stiffness, model.jnt_stiffnesspoly, model.actuator_damping, model.actuator_dampingpoly)
    if (
        (model.nbody, model.nbranch, model.njnt, model.nv, model.ntendon, model.nflex) != (47, 11, 44, 61, 0, 0)
        or model.opt.enableflags & EnableBit.SLEEP
        or model.has_fluid or model.flg_adhesion
        or any(np.any(field.numpy()) for field in fields)
    ):
        raise RuntimeError("Expected SONIC 089's awake rigid tree with DOF damping and no springs or fluid")


class BodyForceStage:
    def __init__(self, model, data, preamble):
        validate_fixture(model)
        gravity_enabled = not (model.opt.disableflags & DisableBit.GRAVITY)
        options = {
            "enable_backward": False,
            "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text()),
        }
        root_vel, comvel, root_acc, acc = motion_kernels(options)
        wrench, subtree, world, bias = wrench_kernels(options)
        damping, gravity, combine = passive_kernels(options, gravity_enabled)
        self.kernels = {
            smooth._comvel_root: (root_vel, (6,), ()),
            smooth._comvel_branch(False): (comvel, (model.nbranch,), (0, 1, 2, 4, 5, 6, 7, 8)),
            smooth._cacc_world: (root_acc, (), (0,)),
            smooth._cacc_branch: (acc, (model.nbranch,), tuple(range(10))),
            smooth._cfrc: (wrench, (model.nbody,), tuple(range(5))),
            smooth._cfrc_subtree: (subtree, (model.nbody,), (0, 1)),
            smooth._cfrc_world: (world, (), (0, 1, 2)),
            smooth._qfrc_bias: (bias, (model.nv,), (0, 1, 2)),
            passive._spring_damper_dof_passive: (damping, (model.njnt,), (0, 2, 4, 9, 10, 17)),
            passive._gravity_force: (gravity, (model.nv,), (0, 2, 3, 4, 5, 6, 7, 8, 9, 10)),
            passive._qfrc_passive_kernel(False, False, gravity_enabled): (combine, (model.nv,), (0, 1, 2, 3, 4)),
        }
        self.worlds = data.nworld
        for generated, _, _ in self.kernels.values():
            wp.load_module(module=generated.module, device=data.qvel.device, block_dim=BLOCK)

    def substitute(self, kernel, kwargs):
        generated, tail, inputs = self.kernels[kernel]
        dim = kwargs["dim"]
        dim = (dim,) if isinstance(dim, int) else tuple(dim)
        if dim != (self.worlds, *tail) or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError(f"Unexpected rigid-body launch for {kernel.key}")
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


def probe_passive_forces(engine, data, rng):
    # Replay nonzero model coefficients without integrating the perturbed forces.
    damping_poly = rng.uniform(0, 1, (data.nworld, engine.nv, 2)).astype(np.float32)
    compensation = rng.uniform(0, 1, (data.nworld, engine.nbody)).astype(np.float32)
    speed = rng.uniform(-4, 4, data.qvel.shape).astype(np.float32)
    speed[0, :2] = [0.0, -0.0]
    engine.dof_dampingpoly = wp.array(damping_poly, dtype=wp.vec2)
    engine.body_gravcomp = wp.array(compensation)
    wp.copy(data.qvel, wp.array(speed))
    passive.passive(engine, data)
    gravity = data.qfrc_gravcomp.numpy()
    damping = data.qfrc_damper.numpy()
    if not np.any(gravity) or not ((damping < 0).any() and (damping > 0).any()):
        raise RuntimeError("Expected active gravity compensation and both signs of damping force")


def verify(preamble, model, worlds):
    engine, data = gpu_data(model, self_contact_state(model), worlds)
    stage = BodyForceStage(engine, data, preamble)
    launch = wp.launch
    counts = dict.fromkeys((kernel.key for kernel in stage.kernels), 0)
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.kernels:
            return launch(kernel, *args, **kwargs)
        generated, candidate = stage.substitute(kernel, kwargs)
        outputs = candidate["outputs"]
        scratch = [wp.clone(output) for output in outputs]
        launch(generated, *args, **dict(candidate, outputs=scratch))
        result = launch(kernel, *args, **kwargs)
        for baseline, generated_output in zip(outputs, scratch, strict=True):
            left = baseline.numpy()
            right = generated_output.numpy()
            if not np.isfinite(right).all():
                raise RuntimeError(f"Nonfinite generated rigid-body result for {kernel.key}")
            np.testing.assert_array_equal(right.view(np.uint32), left.view(np.uint32), err_msg=kernel.key)
            counts[kernel.key] += right.size
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
        probe_passive_forces(engine, data, rng)
    if not all(counts.values()):
        raise RuntimeError(f"Expected all body-force launches, found {counts}")
    return dict(worlds=worlds, steps=STEPS, threads=BLOCK, bit_exact_values=counts)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--worlds", type=int, default=1024)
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
