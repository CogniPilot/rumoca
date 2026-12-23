# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

"""Deploy the shared Modelica Euler updates on MicroDuck's reference launch boundaries."""

import argparse
from contextlib import contextmanager
from pathlib import Path
from typing import Tuple
from unittest.mock import patch

from mujoco_warp._src import forward, util_misc
from mujoco_warp._src.types import JointType, MJ_MAXVAL, ObjType, OverflowType, TrnType
import warp as wp

from cuda_replay import emit_resident_operators


def export(args):
    fixture = Path(__file__).with_name("Agibot089EulerKinematics.mo")
    compact = fixture.with_name("warp_compact_functions.jinja").read_text()
    expressions = fixture.with_name("warp_value_expressions.jinja").read_text()
    angular = fixture.with_name("warp_euler_angular.cuh.jinja").read_text()
    damping = fixture.with_name("warp_euler_damping.cuh.jinja").read_text()
    product = fixture.with_name("warp_euler_product.cuh.jinja").read_text()
    scalar = ("real", [])
    generated, operators = emit_resident_operators(
        args, fixture, "microduck-euler", "RMC_MICRODUCK",
        (
            ("TIME", [scalar] * 2, []),
            ("VELOCITY", [scalar] * 4, []),
            ("TRANSLATE", [("real", [3]), ("real", [3]), scalar, scalar], [3]),
            ("ROTATE", [("real", [4]), ("real", [3]), scalar, scalar], [4]),
            ("SCALAR_POSITION", [("real", [4])], []),
            ("DAMPING_DERIVATIVE", [scalar, ("real", [2]), scalar], []),
        ),
        scalar_binary_operators={"TIME": "add"},
        extra_artifacts={
            "warp_euler_angular.cuh": compact + expressions + angular,
            "warp_euler_damping.cuh": compact + damping,
            "warp_euler_product.cuh": expressions + product,
        },
    )
    path = generated / "microduck_euler.cuh"
    path.write_text(operators + "\n" + (generated / "warp_euler_angular.cuh").read_text()
                    + "\n" + (generated / "warp_euler_damping.cuh").read_text()
                    + "\n" + (generated / "warp_euler_product.cuh").read_text())
    return path


@wp.func_native(r"""
    const void* inputs[] = {&state, &timestep};
    float next;
    void* outputs[] = {&next};
    return RMC_MICRODUCK_TIME(inputs, outputs, nullptr RMC_TYPED_SAME) ? NAN : next;
""")
def advance_time(state: float, timestep: float) -> float:
    """Evaluate the generated Modelica step with Float32 inputs."""


@wp.func_native(r"""
    const void* inputs[] = {&velocity, &acceleration, &timestep, &scale};
    float next;
    void* outputs[] = {&next};
    return RMC_MICRODUCK_VELOCITY(inputs, outputs, nullptr RMC_TYPED_SAME) ? NAN : next;
""")
def advance_velocity(velocity: float, acceleration: float, timestep: float, scale: float) -> float:
    """Evaluate the generated Modelica semi-implicit velocity increment."""


@wp.func_native(r"""
    const void* inputs[] = {position.c, velocity.c, &timestep, &scale};
    wp::vec3 next;
    void* outputs[] = {next.c};
    if (RMC_MICRODUCK_TRANSLATE(inputs, outputs, nullptr RMC_TYPED_SAME) != 0)
        return wp::vec3(NAN, NAN, NAN);
    return next;
""")
def translate_joint(position: wp.vec3, velocity: wp.vec3, timestep: float, scale: float) -> wp.vec3:
    """Advance the linear part of a free joint position."""


@wp.func_native(r"""
    float q[4] = {orientation[0], orientation[1], orientation[2], orientation[3]};
    const void* inputs[] = {q, velocity.c, &timestep, &scale};
    float next[4];
    void* outputs[] = {next};
    if (RMC_MICRODUCK_ROTATE(inputs, outputs, nullptr RMC_TYPED_SAME) != 0)
        return wp::quat(NAN, NAN, NAN, NAN);
    return wp::quat(next[0], next[1], next[2], next[3]);
""")
def rotate_joint(orientation: wp.quat, velocity: wp.vec3, timestep: float, scale: float) -> wp.quat:
    """Advance a free or ball joint orientation."""


@wp.func_native("return rumoca_scale_angular_velocity(velocity, scale);")
def scale_angular_velocity(velocity: wp.vec3, scale: float) -> wp.vec3:
    """Apply the Euler velocity scale to a joint's angular velocity."""


@wp.func_native("return rumoca_angular_speed(velocity);")
def angular_speed(velocity: wp.vec3) -> float:
    """Compute the angular velocity norm."""


@wp.func_native("return rumoca_angular_axis(speed, velocity);")
def angular_axis(speed: float, velocity: wp.vec3) -> wp.vec3:
    """Compute the axis of rotation using the norm of the velocity."""


@wp.func_native("return rumoca_rotation_increment(angle, axis);")
def rotation_increment(angle: float, axis: wp.vec3) -> wp.quat:
    """Form the quaternion for a rotation about the given axis."""


@wp.func_native("return rumoca_normalize_rotation(orientation);")
def normalize_rotation(orientation: wp.quat) -> wp.quat:
    """Normalize the orientation quaternion."""


@wp.func_native("return rumoca_multiply_rotations(left, right);")
def multiply_rotations(left: wp.quat, right: wp.quat) -> wp.quat:
    """Compose two orientation quaternions."""


@wp.func_native(r"""
    float state[4] = {position, velocity, timestep, scale};
    const void* inputs[] = {state};
    float next;
    void* outputs[] = {&next};
    return RMC_MICRODUCK_SCALAR_POSITION(inputs, outputs, nullptr RMC_TYPED_SAME) ? NAN : next;
""")
def advance_scalar_joint(position: float, velocity: float, timestep: float, scale: float) -> float:
    """Advance a hinge or slide joint position."""


@wp.func_native(r"""
    return RMC_MICRODUCK_DAMPING_INCREMENT(timestep, rate);
""")
def scale_by_step_size(timestep: float, rate: float) -> float:
    """Multiply a damping or rotation rate by the Euler step size."""


@wp.func
def rotate_joint_inline(orientation: wp.quat, velocity: wp.vec3, timestep: float, scale: float) -> wp.quat:
    velocity = scale_angular_velocity(velocity, scale)
    speed = angular_speed(velocity)
    axis = angular_axis(speed, velocity)
    angle = scale_by_step_size(timestep, speed)
    increment = rotation_increment(angle, axis)
    unit = normalize_rotation(orientation)
    product = multiply_rotations(unit, increment)
    return normalize_rotation(product)


@wp.func_native(r"""
    const void* inputs[] = {&linear, polynomial.c, &velocity};
    float derivative;
    void* outputs[] = {&derivative};
    return RMC_MICRODUCK_DAMPING_DERIVATIVE(inputs, outputs, nullptr RMC_TYPED_SAME) ? NAN : derivative;
""")
def damping_derivative(linear: float, polynomial: wp.vec2, velocity: float) -> float:
    """Evaluate the generated Modelica derivative of odd polynomial damping."""


@wp.func_native(r"""
    return rumoca_scale_linear_damping(coefficient, gear);
""")
def scale_linear_damping(coefficient: float, gear: float) -> float:
    """Scale the actuator's linear damping coefficient."""


@wp.func_native(r"""
    return rumoca_scale_polynomial_damping(coefficients, gear);
""")
def scale_polynomial_damping(coefficients: wp.vec2, gear: float) -> wp.vec2:
    """Scale the actuator's quadratic and cubic coefficients."""


@wp.func_native(r"""
    return rumoca_accumulate_linear_damping(coefficient, gear, accumulated);
""")
def accumulate_linear_damping(coefficient: float, gear: float, accumulated: float) -> float:
    """Accumulate linear damping in transmission table order."""


@wp.func_native(r"""
    return rumoca_accumulate_polynomial_damping(coefficients, gear, accumulated);
""")
def accumulate_polynomial_damping(coefficients: wp.vec2, gear: float, accumulated: wp.vec2) -> wp.vec2:
    """Accumulate the polynomial coefficients in transmission table order."""


@wp.func_native(r"""
    return rumoca_total_linear_damping(actuator, joint);
""")
def total_linear_damping(actuator: float, joint: float) -> float:
    """Add the joint's linear coefficient after all actuator terms."""


@wp.func_native(r"""
    return rumoca_total_polynomial_damping(actuator, joint);
""")
def total_polynomial_damping(actuator: wp.vec2, joint: wp.vec2) -> wp.vec2:
    """Add the joint's polynomial coefficients after all actuator terms."""


# Deployment follows MuJoCo Warp 4.1.0, forward.py.
# Copyright 2025 The Newton Developers. SPDX-License-Identifier: Apache-2.0
def time_kernel(code):
    options = {"extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=code)}

    @wp.kernel(module="unique", module_options=options)
    def _next_time(
        opt_timestep: wp.array[float], time_in: wp.array[float], time_out: wp.array[float],
    ):
        worldid = wp.tid()
        time_out[worldid] = advance_time(time_in[worldid], opt_timestep[worldid % opt_timestep.shape[0]])

    return _next_time


def velocity_kernel(code, check_badqacc, warn_badqacc, separate_qacc):
    options = {"extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=code)}

    @wp.kernel(module="unique", enable_backward=False, module_options=options)
    def _next_velocity(
        opt_timestep: wp.array[float],
        dof_treeid: wp.array[int],
        qvel_in: wp.array2d[float],
        qacc_in: wp.array2d[float],
        tree_awake_in: wp.array2d[int],
        qacc_step_in: wp.array2d[float],
        qacc_scale_in: float,
        qvel_out: wp.array2d[float],
        overflow_out: wp.array[int],
    ):
        worldid, dofid = wp.tid()
        timestep = opt_timestep[worldid % opt_timestep.shape[0]]
        qacc = qacc_step_in[worldid, dofid] if wp.static(separate_qacc) else qacc_in[worldid, dofid]
        if wp.static(check_badqacc):
            qacc_check = qacc_in[worldid, dofid] if wp.static(separate_qacc) else qacc
            if not wp.isfinite(qacc_check) or wp.abs(qacc_check) > MJ_MAXVAL:
                prev = wp.atomic_or(overflow_out, worldid, OverflowType.BADQACC)
                if wp.static(warn_badqacc) and not (prev & OverflowType.BADQACC):
                    wp.printf(
                        "Nan, Inf or huge value in QACC at world %u DOF %u. The simulation is unstable.\n"
                        "To disable the print warning: m.opt.warn_overflow &= ~mjw.OverflowType.BADQACC (or = 0 for all)\n",
                        worldid,
                        dofid,
                    )
        qvel_out[worldid, dofid] = advance_velocity(qvel_in[worldid, dofid], qacc, timestep, qacc_scale_in)

    return _next_velocity


def position_kernel(code):
    options = {"extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=code)}
    rotate = rotate_joint_inline if "rumoca_multiply_rotations(" in code else rotate_joint

    @wp.kernel(module="unique", enable_backward=False, module_options=options)
    def _next_position(
        opt_timestep: wp.array[float],
        body_treeid: wp.array[int],
        jnt_type: wp.array[int],
        jnt_qposadr: wp.array[int],
        jnt_dofadr: wp.array[int],
        jnt_bodyid: wp.array[int],
        qpos_in: wp.array2d[float],
        qvel_in: wp.array2d[float],
        tree_awake_in: wp.array2d[int],
        qvel_scale_in: float,
        qpos_out: wp.array2d[float],
    ):
        worldid, jntid = wp.tid()
        timestep = opt_timestep[worldid % opt_timestep.shape[0]]
        jnttype = jnt_type[jntid]
        qpos_adr = jnt_qposadr[jntid]
        dof_adr = jnt_dofadr[jntid]
        qpos = qpos_in[worldid]
        qpos_next = qpos_out[worldid]
        qvel = qvel_in[worldid]

        if jnttype == JointType.FREE:
            qpos_pos = wp.vec3(qpos[qpos_adr], qpos[qpos_adr + 1], qpos[qpos_adr + 2])
            qvel_lin = wp.vec3(qvel[dof_adr], qvel[dof_adr + 1], qvel[dof_adr + 2])
            qpos_new = translate_joint(qpos_pos, qvel_lin, timestep, qvel_scale_in)
            qpos_quat = wp.quat(qpos[qpos_adr + 3], qpos[qpos_adr + 4], qpos[qpos_adr + 5], qpos[qpos_adr + 6])
            qvel_ang = wp.vec3(qvel[dof_adr + 3], qvel[dof_adr + 4], qvel[dof_adr + 5])
            qpos_quat_new = rotate(qpos_quat, qvel_ang, timestep, qvel_scale_in)
            qpos_next[qpos_adr + 0] = qpos_new[0]
            qpos_next[qpos_adr + 1] = qpos_new[1]
            qpos_next[qpos_adr + 2] = qpos_new[2]
            qpos_next[qpos_adr + 3] = qpos_quat_new[0]
            qpos_next[qpos_adr + 4] = qpos_quat_new[1]
            qpos_next[qpos_adr + 5] = qpos_quat_new[2]
            qpos_next[qpos_adr + 6] = qpos_quat_new[3]
        elif jnttype == JointType.BALL:
            qpos_quat = wp.quat(qpos[qpos_adr + 0], qpos[qpos_adr + 1], qpos[qpos_adr + 2], qpos[qpos_adr + 3])
            qvel_ang = wp.vec3(qvel[dof_adr], qvel[dof_adr + 1], qvel[dof_adr + 2])
            qpos_quat_new = rotate(qpos_quat, qvel_ang, timestep, qvel_scale_in)
            qpos_next[qpos_adr + 0] = qpos_quat_new[0]
            qpos_next[qpos_adr + 1] = qpos_quat_new[1]
            qpos_next[qpos_adr + 2] = qpos_quat_new[2]
            qpos_next[qpos_adr + 3] = qpos_quat_new[3]
        else:
            qpos_next[qpos_adr] = advance_scalar_joint(qpos[qpos_adr], qvel[dof_adr], timestep, qvel_scale_in)

    return _next_position


def damping_kernel(code):
    options = {"extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=code)}

    @wp.kernel(module="unique", enable_backward=False, module_options=options)
    def _euler_damp_qfrc(
        opt_timestep: wp.array[float],
        dof_treeid: wp.array[int],
        M_rownnz: wp.array[int],
        M_rowadr: wp.array[int],
        tree_awake_in: wp.array2d[int],
        damp_deriv: wp.array2d[float],
        M_integration_out: wp.array2d[float],
    ):
        worldid, tid = wp.tid()
        timestep = opt_timestep[worldid % opt_timestep.shape[0]]
        adr = M_rowadr[tid] + M_rownnz[tid] - 1
        M_integration_out[worldid, adr] += scale_by_step_size(timestep, damp_deriv[worldid, tid])

    return _euler_damp_qfrc


# Array routing follows MuJoCo Warp 4.1.0, util_misc.py.
@wp.func
def targets_damping_object(
    actuator_trntype: wp.array[int], actuator_trnid: wp.array[wp.vec2i],
    objtype: int, objid: int, actuatorid: int,
) -> bool:
    if actuator_trnid[actuatorid][0] != objid:
        return False
    transmission = actuator_trntype[actuatorid]
    if objtype == ObjType.JOINT:
        return transmission == TrnType.JOINT or transmission == TrnType.JOINTINPARENT
    return transmission == TrnType.TENDON


@wp.func
def actuator_damping_coefficients(
    actuator_trntype: wp.array[int],
    actuator_trnid: wp.array[wp.vec2i],
    actuator_damping: wp.array2d[float],
    actuator_dampingpoly: wp.array2d[wp.vec2],
    actuator_gear: wp.array2d[wp.spatial_vector],
    worldid: int, objtype: int, objid: int, actuatorid: int,
) -> Tuple[float, wp.vec2]:
    damping = float(0.0)
    dpoly = wp.vec2(0.0)
    if actuatorid >= 0:
        gear = actuator_gear[worldid % actuator_gear.shape[0], actuatorid][0]
        damping = scale_linear_damping(actuator_damping[worldid % actuator_damping.shape[0], actuatorid], gear)
        dpoly = scale_polynomial_damping(actuator_dampingpoly[worldid % actuator_dampingpoly.shape[0], actuatorid], gear)
    elif actuatorid < -1:
        for k in range(actuator_trntype.shape[0]):
            if not targets_damping_object(actuator_trntype, actuator_trnid, objtype, objid, k):
                continue
            gear = actuator_gear[worldid % actuator_gear.shape[0], k][0]
            damping = accumulate_linear_damping(actuator_damping[worldid % actuator_damping.shape[0], k], gear, damping)
            dpoly = accumulate_polynomial_damping(
                actuator_dampingpoly[worldid % actuator_dampingpoly.shape[0], k], gear, dpoly,
            )
    return damping, dpoly


@wp.func
def joint_damping_coefficients(
    jnt_actuatorid: wp.array[int],
    dof_jntid: wp.array[int],
    dof_damping: wp.array2d[float],
    dof_dampingpoly: wp.array2d[wp.vec2],
    actuator_trntype: wp.array[int],
    actuator_trnid: wp.array[wp.vec2i],
    actuator_damping: wp.array2d[float],
    actuator_dampingpoly: wp.array2d[wp.vec2],
    actuator_gear: wp.array2d[wp.spatial_vector],
    worldid: int, dofid: int,
) -> Tuple[float, wp.vec2]:
    jntid = dof_jntid[dofid]
    damping, dpoly = actuator_damping_coefficients(
        actuator_trntype, actuator_trnid, actuator_damping, actuator_dampingpoly,
        actuator_gear, worldid, ObjType.JOINT, jntid, jnt_actuatorid[jntid],
    )
    damping = total_linear_damping(damping, dof_damping[worldid % dof_damping.shape[0], dofid])
    dpoly = total_polynomial_damping(dpoly, dof_dampingpoly[worldid % dof_dampingpoly.shape[0], dofid])
    return damping, dpoly


def damping_derivative_kernel(code):
    options = {"extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=code)}
    generated_coefficients = "rumoca_total_polynomial_damping(" in code
    coefficients = joint_damping_coefficients if generated_coefficients else util_misc.dof_damping_total

    @wp.kernel(module="unique", enable_backward=False, module_options=options)
    def _compute_damping_deriv(
        jnt_actuatorid: wp.array[int],
        dof_jntid: wp.array[int],
        dof_treeid: wp.array[int],
        dof_damping: wp.array2d[float],
        dof_dampingpoly: wp.array2d[wp.vec2],
        actuator_trntype: wp.array[int],
        actuator_trnid: wp.array[wp.vec2i],
        actuator_damping: wp.array2d[float],
        actuator_dampingpoly: wp.array2d[wp.vec2],
        actuator_gear: wp.array2d[wp.spatial_vector],
        qvel_in: wp.array2d[float],
        tree_awake_in: wp.array2d[int],
        deriv_out: wp.array2d[float],
    ):
        worldid, tid = wp.tid()
        damping, dpoly = coefficients(
            jnt_actuatorid, dof_jntid, dof_damping, dof_dampingpoly,
            actuator_trntype, actuator_trnid, actuator_damping, actuator_dampingpoly,
            actuator_gear, worldid, tid,
        )
        v = qvel_in[worldid, tid]
        deriv_out[worldid, tid] = damping_derivative(damping, dpoly, v)

    return _compute_damping_deriv


@contextmanager
def replace_euler(preamble, steps):
    code = preamble.read_text()
    routes = {forward._next_time: time_kernel(code)}
    stages = {"time": forward._next_time}
    optional = (
        ("position", forward._next_position, position_kernel, "#define RMC_MICRODUCK_ROTATE "),
        ("damping", forward._euler_damp_qfrc, damping_kernel, "float RMC_MICRODUCK_DAMPING_INCREMENT("),
        ("damping_derivative", forward._compute_damping_deriv, damping_derivative_kernel,
         "#define RMC_MICRODUCK_DAMPING_DERIVATIVE "),
    )
    for name, stock, factory, binding in optional:
        if binding in code:
            kernel = stock(False)
            stages[name] = kernel
            routes[kernel] = factory(code)
    velocity_entries = set()
    for check, warn in ((False, False), (True, False), (True, True)):
        for separate in (False, True):
            kernel = forward._next_velocity(False, check, warn, separate)
            velocity_entries.add(kernel)
            routes[kernel] = velocity_kernel(code, check, warn, separate)
    original = wp.launch
    launches = dict.fromkeys(routes, 0)

    def dispatch(kernel, *args, **kwargs):
        if kernel in routes:
            launches[kernel] += 1
        return original(routes.get(kernel, kernel), *args, **kwargs)

    with patch.object(wp, "launch", dispatch):
        yield
    counts = {name: launches[kernel] for name, kernel in stages.items()}
    counts["velocity"] = sum(launches[kernel] for kernel in velocity_entries)
    if any(count != steps for count in counts.values()):
        raise RuntimeError(f"Unexpected MicroDuck Euler launch counts {counts}. Expected {steps} each")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    args.compiler, args.msl = args.compiler.resolve(), args.msl.resolve()
    print(export(args))
