# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Freeze the pinned SONIC 089 free-motion dynamics inputs and stage outputs."""

import argparse
from contextlib import ExitStack
import hashlib
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import forward, smooth
from mujoco_warp._src.types import DeterminismType, DisableBit, MJ_MAXVAL, OverflowType
import numpy as np
import warp as wp

from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state, start_state


MODEL_FIELDS = {
    "qpos0": "<f4",
    "body_parentid": "<i4",
    "body_jntnum": "<i4",
    "body_jntadr": "<i4",
    "body_pos": "<f4",
    "body_quat": "<f4",
    "jnt_type": "<i4",
    "jnt_qposadr": "<i4",
    "jnt_pos": "<f4",
    "jnt_axis": "<f4",
    "body_branches": "<i4",
    "body_branch_start": "<i4",
    "body_ipos": "<f4",
    "body_iquat": "<f4",
    "body_mass": "<f4",
    "body_subtreemass": "<f4",
    "body_subtreenum": "<i4",
    "body_rootid": "<i4",
    "body_inertia": "<f4",
    "jnt_dofadr": "<i4",
    "jnt_bodyid": "<i4",
    "dof_bodyid": "<i4",
    "dof_parentid": "<i4",
    "dof_armature": "<f4",
    "M_rownnz": "<i4",
    "M_rowadr": "<i4",
}

STATE_FIELDS = ("qpos", "xpos", "xquat", "xanchor", "xaxis", "xipos", "xiquat",
                "subtree_com", "cinert", "cdof", "crb", "M")

FORCE_MODEL = {
    "body_dofadr": "<i4", "body_dofnum": "<i4", "body_gravcomp": "<f4",
    "body_isdofancestor": "<i4", "dof_damping": "<f4", "dof_dampingpoly": "<f4",
    "dof_jntid": "<i4", "jnt_actgravcomp": "<i4", "jnt_actfrclimited": "<i4",
    "jnt_actfrcrange": "<f4", "actuator_ctrladr": "<i4", "actuator_gainprm": "<f4",
    "actuator_gear": "<f4", "actuator_trnid": "<i4",
}
FORCE_INPUTS = ("qvel", "ctrl", "qfrc_applied")
FORCE_REAL_OUTPUTS = (
    "cvel", "cdof_dot", "cacc", "cfrc_int", "qfrc_bias", "qfrc_spring",
    "qfrc_damper", "qfrc_gravcomp", "qfrc_passive", "actuator_length",
    "actuator_moment", "actuator_velocity", "actuator_force", "qfrc_actuator",
    "qfrc_smooth",
)
FORCE_INDEX_OUTPUTS = ("moment_rownnz", "moment_rowadr", "moment_colind")
EULER_INPUTS = ("qacc", "step_acceleration", "overflow")
EULER_OUTPUTS = ("damping_derivative", "damped_mass", "qpos", "qvel", "time", "overflow")
INERTIA_INPUTS = ("constraint_mass_acceleration",)
INERTIA_OUTPUTS = ("qacc_smooth", "step_acceleration")
GEOMETRY_FIELDS = {"geom_bodyid": "<i4", "geom_pos": "<f4", "geom_quat": "<f4"}
GEOMETRY_OUTPUTS = ("geom_xpos", "geom_xquat")


def write_model(model, fields, output):
    for field, dtype in fields.items():
        values = np.ascontiguousarray(getattr(model, field).numpy(), dtype=dtype)
        (output / f"{field}.bin").write_bytes(values.tobytes())


def write_fields(stream, data, fields, dtype):
    for field in fields:
        write_array(stream, getattr(data, field), dtype)


def write_array(stream, value, dtype):
    values = np.ascontiguousarray(value.numpy(), dtype=dtype)
    stream.write(values.tobytes())


def set_control(data, rng, step):
    if step % 4 == 0:
        wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))


class BroadphaseSnapshots:
    def __init__(self, model, data, directory, stack):
        from broadphase_warp import PAIRS, THREADS, queue_records, reference_kernel

        self.kernel = reference_kernel(model)
        self.queue_records = queue_records
        self.outputs = stack.enter_context((directory / "broadphase-outputs.bin").open("wb"))
        self.snapshots = 0
        suggested, minimum_grid = wp.get_suggested_block_size(self.kernel, data.geom_xpos.device)
        cap = 8 * suggested * minimum_grid // THREADS
        grid = min((data.nworld * PAIRS + THREADS - 1) // THREADS, cap)
        self.layout = dict(block=THREADS, grid=grid, max_blocks=cap, capacity=data.naconmax)
        write_model(model, {
            "geom_type": "<i4", "geom_aabb": "<f4", "geom_rbound": "<f4",
            "geom_margin": "<f4", "geom_gap": "<f4",
            "nxn_geom_pair_filtered": "<i4", "nxn_pairid_filtered": "<i4",
        }, directory)

    def sample(self, kernel, arguments):
        if kernel is not self.kernel:
            return
        outputs = arguments["outputs"]
        entries = int(outputs[0].numpy()[0])
        if not 0 <= entries <= self.layout["capacity"]:
            raise ValueError("Stock SONIC 089 broadphase overflowed during the parity capture")
        self.outputs.write(np.asarray([entries], dtype="<i4").tobytes())
        records = self.queue_records(outputs, entries)
        self.outputs.write(np.ascontiguousarray(records, dtype="<i4").tobytes())
        self.snapshots += 1


class EulerSnapshots:
    def __init__(self, model, inputs, outputs, broadphase=None):
        warn = bool(int(model.opt.warn_overflow) & OverflowType.BADQACC)
        self.next_velocity = forward._next_velocity(False, True, warn, True)
        self.damping = forward._compute_damping_deriv(False)
        self.damp_mass = forward._euler_damp_qfrc(False)
        self.launch = wp.launch
        self.inputs = inputs
        self.outputs = outputs
        self.phases = []
        self.broadphase = broadphase

    def sample(self, kernel, *args, **kwargs):
        if kernel is self.next_velocity:
            write_array(self.inputs, kwargs["inputs"][3], "<f4")
            write_array(self.inputs, kwargs["inputs"][5], "<f4")
            write_array(self.inputs, kwargs["outputs"][1], "<i4")
            self.phases.append("velocity")
        result = self.launch(kernel, *args, **kwargs)
        if self.broadphase is not None:
            self.broadphase.sample(kernel, kwargs)
        if kernel is self.damping or kernel is self.damp_mass:
            write_array(self.outputs, kwargs["outputs"][0], "<f4")
            self.phases.append("derivative" if kernel is self.damping else "mass")
        return result

    def finish_step(self, data):
        if self.phases != ["derivative", "mass", "velocity"]:
            raise ValueError(f"Unexpected explicit Euler boundaries: {self.phases}")
        self.phases.clear()
        write_fields(self.outputs, data, ("qpos", "qvel", "time"), "<f4")
        write_array(self.outputs, data.overflow, "<i4")


class InertiaSnapshots:
    def __init__(self, model, data, directory, stack):
        tile, = model.M_tiles
        if (tile.size, tile.adr.numpy().tolist(), data.M.shape[1]) != (61, [0], 654):
            raise ValueError("Expected the pinned indexed SONIC inertia tile")
        gather = np.ascontiguousarray(tile.elemid.numpy(), dtype="<i4").reshape(61, 61)
        if gather.min() != 0 or gather.max() != 654:
            raise ValueError("Unexpected mass tile index range")
        (directory / "inertia_gather.bin").write_bytes(gather.tobytes())
        self.inputs = stack.enter_context((directory / "inertia-inputs.bin").open("wb"))
        self.outputs = stack.enter_context((directory / "inertia-outputs.bin").open("wb"))
        self.model = model
        self.data = data
        self.solve = smooth.factor_solve_i
        self.phases = []

    def sample(self, model, data, mass, factor, diagonal, output, rhs, store_factor=True):
        is_smooth = mass is self.data.M
        if model is not self.model or data is not self.data or store_factor:
            raise ValueError("Unexpected SONIC inertia solve or factor publication")
        if is_smooth:
            if rhs is not data.qfrc_smooth or output is not data.qacc_smooth:
                raise ValueError("Unexpected smooth force or acceleration buffer")
        else:
            if rhs is not data.efc.Ma:
                raise ValueError("Unexpected constraint mass-acceleration buffer")
            write_array(self.inputs, rhs, "<f4")
        self.solve(model, data, mass, factor, diagonal, output, rhs, store_factor=store_factor)
        write_array(self.outputs, output, "<f4")
        self.phases.append(is_smooth)


def capture_euler(model, data, output, rng, inertia, geometry, broadphase):
    with ExitStack() as stack:
        inputs = stack.enter_context((output / "euler-inputs.bin").open("wb"))
        outputs = stack.enter_context((output / "euler-outputs.bin").open("wb"))
        solves = InertiaSnapshots(model, data, output, stack) if inertia else None
        if solves is not None:
            stack.enter_context(patch.object(smooth, "factor_solve_i", solves.sample))
        capture_forces(model, data, output, rng, EulerSnapshots(model, inputs, outputs, broadphase), geometry)
        if solves is not None and solves.phases != [True, False] * STEPS:
            raise ValueError("Expected smooth and damped solves in every stock Euler step")


def capture_forces(model, data, output, rng, euler, geometry=None):
    from actuation_warp import validate_fixture as validate_actuation
    from body_force_warp import validate_fixture as validate_body

    validate_body(model)
    validate_actuation(model, data)
    if model.opt.disableflags & (DisableBit.GRAVITY | DisableBit.DAMPER):
        raise ValueError("Pinned force trace requires gravity and damping")
    write_model(model, FORCE_MODEL, output)
    write_model(model.opt, {"gravity": "<f4"}, output)
    original = forward.xfrc_accumulate
    snapshots = 0
    with (
        (output / "samples.bin").open("wb") as samples,
        (output / "force-inputs.bin").open("wb") as inputs,
        (output / "force-outputs.bin").open("wb") as outputs,
    ):
        def sample_before_solve(engine, state, force):
            nonlocal snapshots
            if engine is not model or state is not data or force is not data.qfrc_smooth:
                raise ValueError("Unexpected applied-wrench launch in SONIC free motion")
            if np.any(state.xfrc_applied.numpy()):
                raise ValueError("Pinned trajectory has no applied body wrenches")
            write_fields(samples, state, STATE_FIELDS, "<f4")
            write_fields(inputs, state, FORCE_INPUTS, "<f4")
            write_fields(outputs, state, FORCE_REAL_OUTPUTS, "<f4")
            write_fields(outputs, state, FORCE_INDEX_OUTPUTS, "<i4")
            if geometry is not None:
                write_fields(geometry, state, GEOMETRY_OUTPUTS, "<f4")
            snapshots += 1
            return original(engine, state, force)

        with patch.object(forward, "xfrc_accumulate", sample_before_solve):
            for step in range(STEPS):
                set_control(data, rng, step)
                if euler is None:
                    mjw.step(model, data)
                else:
                    with patch.object(wp, "launch", euler.sample):
                        mjw.step(model, data)
                    euler.finish_step(data)
    if snapshots != STEPS:
        raise ValueError(f"Expected {STEPS} stock force snapshots, got {snapshots}")


def capture_prefix(model, data, output, rng):
    with (output / "samples.bin").open("wb") as stream:
        for step in range(STEPS):
            set_control(data, rng, step)
            smooth.kinematics(model, data)
            smooth.com_pos(model, data)
            smooth.crb(model, data)
            write_fields(stream, data, STATE_FIELDS, "<f4")
            mjw.step(model, data)


def capture(xml, output, worlds, forces, euler, inertia, geometry=False, broadphase=False, self_contact=False):
    check_gpu_versions()
    digest = hashlib.sha256(xml.read_bytes()).hexdigest()
    if digest != "2be200da3c8c4a994f2fc4a97ee6648aa6f2d266e36f0dcc5265bf63edb9bac1":
        raise ValueError("Expected the pinned SONIC 089 deployment MJCF")
    model = load(xml)
    if self_contact:
        initial = self_contact_state(model)
    else:
        initial = start_state(model, "collision" if broadphase else "free")
    initial.time = 0
    with wp.ScopedDevice("cuda:0"):
        gpu_model, data = gpu_data(model, initial, worlds)
        gpu_model.opt.deterministic = DeterminismType.ALL
        if (gpu_model.nbody, gpu_model.njnt, gpu_model.nv, gpu_model.nbranch, data.M.shape[1]) != (47, 44, 61, 11, 654):
            raise ValueError("Unexpected SONIC 089 deployment dimensions")
        output.mkdir()
        write_model(gpu_model, MODEL_FIELDS, output)
        rng = np.random.default_rng(157)
        metadata = {
            "model_sha256": digest,
            "worlds": worlds,
            "steps": STEPS,
            "branch_entries": gpu_model.body_branches.size,
            "state_fields": STATE_FIELDS,
        }
        if forces:
            metadata["force_inputs"] = FORCE_INPUTS
            metadata["force_outputs"] = FORCE_REAL_OUTPUTS + FORCE_INDEX_OUTPUTS
            if euler:
                if gpu_model.opt.disableflags & DisableBit.EULERDAMP or np.any(gpu_model.jnt_actuatorid.numpy() != -1):
                    raise ValueError("Expected awake Euler damping without actuator damping")
                if np.any(data.time.numpy()) or MJ_MAXVAL != 1e10 or int(OverflowType.BADQACC) != 1 << 12:
                    raise ValueError("Unexpected pinned Euler initial time or diagnostic ABI")
                write_model(gpu_model.opt, {"timestep": "<f4"}, output)
                metadata["euler_inputs"] = EULER_INPUTS
                metadata["euler_outputs"] = EULER_OUTPUTS
                metadata["warn_badqacc"] = bool(int(gpu_model.opt.warn_overflow) & OverflowType.BADQACC)
                if inertia:
                    metadata["inertia_inputs"] = INERTIA_INPUTS
                    metadata["inertia_outputs"] = INERTIA_OUTPUTS
                with ExitStack() as stack:
                    geometry_stream = None
                    if geometry:
                        write_model(gpu_model, GEOMETRY_FIELDS, output)
                        metadata["geometry_outputs"] = GEOMETRY_OUTPUTS
                        geometry_stream = stack.enter_context((output / "geometry-outputs.bin").open("wb"))
                    pairs = BroadphaseSnapshots(gpu_model, data, output, stack) if broadphase else None
                    capture_euler(gpu_model, data, output, rng, inertia, geometry_stream, pairs)
                    if pairs is not None:
                        if pairs.snapshots != STEPS:
                            raise ValueError("Expected one stock broadphase launch per physics step")
                        metadata["broadphase"] = pairs.layout
            else:
                capture_forces(gpu_model, data, output, rng, None)
        else:
            capture_prefix(gpu_model, data, output, rng)
        (output / "reference.json").write_text(json.dumps(metadata, indent=2) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--worlds", type=int, default=320)
    parser.add_argument("--forces", action="store_true", help="capture through smooth force assembly")
    parser.add_argument("--euler", action="store_true", help="also capture Euler integration and its solver inputs")
    parser.add_argument("--inertia", action="store_true", help="also capture both inertia solves in each Euler step")
    parser.add_argument("--geometry", action="store_true", help="also capture world collision geometry frames")
    parser.add_argument("--broadphase", action="store_true", help="capture the collision trajectory and its NXN candidate queue")
    parser.add_argument("--self-contact", action="store_true", help="start at the sampled upper-body contact pose")
    args = parser.parse_args()
    if args.worlds <= 0:
        parser.error("--worlds must be positive")
    if args.euler and not args.forces:
        parser.error("--euler requires --forces")
    if args.inertia and not args.euler:
        parser.error("--inertia requires --euler")
    if args.geometry and not args.euler:
        parser.error("--geometry requires --euler")
    if args.broadphase and not args.geometry:
        parser.error("--broadphase requires --geometry")
    if args.self_contact and not args.broadphase:
        parser.error("--self-contact requires --broadphase")
    capture(args.xml.resolve(), args.output, args.worlds, args.forces, args.euler, args.inertia,
            args.geometry, args.broadphase, args.self_contact)
