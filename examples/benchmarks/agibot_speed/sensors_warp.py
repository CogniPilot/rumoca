"""Validate and deploy SONIC 089's Modelica-generated joint and IMU readings."""

# SPDX-License-Identifier: Apache-2.0
# Launch and publication logic adapted from MuJoCo Warp 4.1.0, sensor.py.
# Copyright 2025 The Newton Developers.

import argparse
from contextlib import contextmanager
from inspect import signature
import json
from pathlib import Path
from unittest.mock import patch

from mujoco import mjtDataType
import mujoco_warp as mjw
from mujoco_warp._src import sensor
from mujoco_warp._src.types import DataType, JointType, ObjType, SensorType
import numpy as np
import warp as wp

from cuda_replay import emit_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state

BLOCK = 256
SENSORS = {
    SensorType.JOINTPOS: (ObjType.JOINT, DataType.REAL, 1, 29),
    SensorType.JOINTVEL: (ObjType.JOINT, DataType.REAL, 1, 29),
    SensorType.JOINTACTFRC: (ObjType.JOINT, DataType.REAL, 1, 29),
    SensorType.FRAMEPOS: (ObjType.SITE, DataType.REAL, 3, 2),
    SensorType.FRAMEQUAT: (ObjType.SITE, mjtDataType.mjDATATYPE_QUATERNION, 4, 2),
    SensorType.VELOCIMETER: (ObjType.SITE, DataType.REAL, 3, 2),
    SensorType.GYRO: (ObjType.SITE, DataType.REAL, 3, 2),
    SensorType.ACCELEROMETER: (ObjType.SITE, DataType.REAL, 3, 2),
    SensorType.SUBTREEANGMOM: (ObjType.BODY, DataType.REAL, 3, 1),
}


def emit_preamble(args):
    real = ("real", [])
    vec3 = ("real", [3])
    quat = ("real", [4])
    vec6 = ("real", [6])
    fixture = Path(__file__).with_name("Agibot089Sensors.mo")
    generated, operators = emit_resident_operators(
        args, fixture, "agibot-089-sensors", "RMC_SENSOR",
        [("READING", [real, real], []), ("GYRO", [quat, vec6], [3]),
         ("VELOCIMETER", [quat, vec6, vec3, vec3], [3]), ("ACCELEROMETER", [quat, vec6, vec6, vec3, vec3], [3])],
    )
    preamble = generated / "sensors.cuh"
    preamble.write_text(operators + "\n")
    return preamble


@wp.func_native(r"""
    const void* inputs[] = {&value, &cutoff};
    float result;
    void* outputs[] = {&result};
    if (RMC_SENSOR_READING(inputs, outputs, nullptr) != 0) return NAN;
    return result;
""")
def real_reading(value: float, cutoff: float) -> float:
    """Apply the configured cutoff of a real sensor channel."""


@wp.func_native(r"""
    const float frame[] = {orientation.x, orientation.y, orientation.z, orientation.w};
    const void* inputs[] = {frame, velocity.c};
    wp::vec3 result;
    void* outputs[] = {result.c};
    if (RMC_SENSOR_GYRO(inputs, outputs, nullptr) != 0) return wp::vec3(NAN);
    return result;
""")
def gyro(orientation: wp.quat, velocity: wp.spatial_vector) -> wp.vec3:
    """Project body angular velocity into the sensor frame."""


@wp.func_native(r"""
    const float frame[] = {orientation.x, orientation.y, orientation.z, orientation.w};
    const void* inputs[] = {frame, velocity.c, point.c, centroid.c};
    wp::vec3 result;
    void* outputs[] = {result.c};
    if (RMC_SENSOR_VELOCIMETER(inputs, outputs, nullptr) != 0) return wp::vec3(NAN);
    return result;
""")
def velocimeter(orientation: wp.quat, velocity: wp.spatial_vector, point: wp.vec3, centroid: wp.vec3) -> wp.vec3:
    """Shift the linear velocity to the site and project into its frame."""


@wp.func_native(r"""
    const float frame[] = {orientation.x, orientation.y, orientation.z, orientation.w};
    const void* inputs[] = {frame, velocity.c, acceleration.c, point.c, centroid.c};
    wp::vec3 result;
    void* outputs[] = {result.c};
    if (RMC_SENSOR_ACCELEROMETER(inputs, outputs, nullptr) != 0) return wp::vec3(NAN);
    return result;
""")
def accelerometer(orientation: wp.quat, velocity: wp.spatial_vector, acceleration: wp.spatial_vector,
                  point: wp.vec3, centroid: wp.vec3) -> wp.vec3:
    """Compute local specific force including the angular velocity correction."""


@wp.func
def write_real_vector(value: wp.vec3, cutoff: float, output: wp.array[float], address: int):
    for component in range(3):
        output[address + component] = real_reading(value[component], cutoff)


def sensor_kernels(options):
    @wp.kernel(module="unique", module_options=options, grid_stride=False)
    def _rumoca_sensor_pos(
        jnt_qposadr: wp.array[int], kind: wp.array[int], object_id: wp.array[int], address: wp.array[int],
        cutoff: wp.array[float], sensors: wp.array[int], qpos: wp.array2d[float],
        site_position: wp.array2d[wp.vec3], site_orientation: wp.array2d[wp.quat], readings: wp.array2d[float],
    ):
        world, lane = wp.tid()
        sensor_id = sensors[lane]
        obj = object_id[sensor_id]
        start = address[sensor_id]
        out = readings[world]
        if kind[sensor_id] == SensorType.JOINTPOS.value:
            out[start] = real_reading(qpos[world, jnt_qposadr[obj]], cutoff[sensor_id])
        elif kind[sensor_id] == SensorType.FRAMEPOS.value:
            write_real_vector(site_position[world, obj], cutoff[sensor_id], out, start)
        else:
            orientation = site_orientation[world, obj]
            for component in range(4):
                out[start + component] = orientation[component]

    @wp.kernel(module="unique", module_options=options, grid_stride=False)
    def _rumoca_sensor_vel(
        body_root: wp.array[int], jnt_dofadr: wp.array[int], site_body: wp.array[int],
        kind: wp.array[int], object_id: wp.array[int], address: wp.array[int],
        cutoff: wp.array[float], sensors: wp.array[int], qvel: wp.array2d[float],
        site_position: wp.array2d[wp.vec3], site_orientation: wp.array2d[wp.quat],
        center: wp.array2d[wp.vec3], velocity: wp.array2d[wp.spatial_vector],
        momentum: wp.array2d[wp.vec3], readings: wp.array2d[float],
    ):
        world, lane = wp.tid()
        sensor_id = sensors[lane]
        obj = object_id[sensor_id]
        start = address[sensor_id]
        out = readings[world]
        threshold = cutoff[sensor_id]
        mode = kind[sensor_id]
        if mode == SensorType.JOINTVEL.value:
            out[start] = real_reading(qvel[world, jnt_dofadr[obj]], threshold)
        elif mode == SensorType.SUBTREEANGMOM.value:
            write_real_vector(momentum[world, obj], threshold, out, start)
        elif mode == SensorType.GYRO.value:
            value = gyro(site_orientation[world, obj], velocity[world, site_body[obj]])
            write_real_vector(value, threshold, out, start)
        else:
            body = site_body[obj]
            value = velocimeter(site_orientation[world, obj], velocity[world, body], site_position[world, obj],
                                center[world, body_root[body]])
            write_real_vector(value, threshold, out, start)

    @wp.kernel(module="unique", module_options=options, grid_stride=False)
    def _rumoca_sensor_acc(
        body_root: wp.array[int], jnt_dofadr: wp.array[int], site_body: wp.array[int],
        kind: wp.array[int], object_id: wp.array[int], address: wp.array[int],
        cutoff: wp.array[float], sensors: wp.array[int], site_position: wp.array2d[wp.vec3],
        site_orientation: wp.array2d[wp.quat], center: wp.array2d[wp.vec3], velocity: wp.array2d[wp.spatial_vector],
        force: wp.array2d[float], acceleration: wp.array2d[wp.spatial_vector], readings: wp.array2d[float],
    ):
        world, lane = wp.tid()
        sensor_id = sensors[lane]
        obj = object_id[sensor_id]
        start = address[sensor_id]
        out = readings[world]
        threshold = cutoff[sensor_id]
        if kind[sensor_id] == SensorType.JOINTACTFRC.value:
            out[start] = real_reading(force[world, jnt_dofadr[obj]], threshold)
        else:
            body = site_body[obj]
            value = accelerometer(site_orientation[world, obj], velocity[world, body], acceleration[world, body],
                                  site_position[world, obj], center[world, body_root[body]])
            write_real_vector(value, threshold, out, start)

    return _rumoca_sensor_pos, _rumoca_sensor_vel, _rumoca_sensor_acc


def validate_fixture(model):
    kind = model.sensor_type.numpy()
    object_type = model.sensor_objtype.numpy()
    datatype = model.sensor_datatype.numpy()
    ids = model.sensor_objid.numpy()
    if (
        set(kind) != set(SENSORS) or np.any(model.sensor_refid.numpy() != -1)
        or model.nhistory or model.callback.sensor
    ):
        raise RuntimeError("Expected SONIC 089's unreferenced, immediate sensors")
    for mode, (obj, data, _, count) in SENSORS.items():
        active = kind == mode
        if np.count_nonzero(active) != count or np.any(object_type[active] != obj) or np.any(datatype[active] != data):
            raise RuntimeError(f"Unexpected sensor configuration for {mode.name}")
    joints = ids[object_type == ObjType.JOINT]
    if np.any(model.jnt_type.numpy()[joints] != JointType.HINGE):
        raise RuntimeError("Expected scalar hinge sensors")
    return kind


class SensorStage:
    def __init__(self, model, data, preamble):
        types = validate_fixture(model)
        options = {
            "enable_backward": False,
            "extra_build_options": wp.ModuleBuildOptions(extra_cuda_preamble=preamble.read_text()),
        }
        position, velocity, acceleration = sensor_kernels(options)
        meta = ("sensor_type", "sensor_objid", "sensor_adr", "sensor_cutoff")
        imu = ("site_xpos_in", "site_xquat_in", "subtree_com_in", "cvel_in")
        self.kernels = {
            sensor._sensor_pos: (
                position, model.sensor_pos_adr,
                ("jnt_qposadr", *meta, "sensor_pos_adr", "qpos_in", "site_xpos_in", "site_xquat_in"),
            ),
            sensor._sensor_vel: (
                velocity, model.sensor_vel_adr,
                ("body_rootid", "jnt_dofadr", "site_bodyid", *meta, "sensor_vel_adr", "qvel_in", *imu, "subtree_angmom_in"),
            ),
            sensor._sensor_acc: (
                acceleration, model.sensor_acc_adr,
                ("body_rootid", "jnt_dofadr", "site_bodyid", *meta, "sensor_acc_adr", *imu, "qfrc_actuator_in", "cacc_in"),
            ),
        }
        self.worlds = data.nworld
        self.input_index = {}
        self.channels = {}
        addresses = model.sensor_adr.numpy()
        for kernel, (generated, sensors, inputs) in self.kernels.items():
            names = list(signature(kernel.func).parameters)
            self.input_index[kernel] = tuple(names.index(name) for name in inputs)
            self.channels[kernel] = np.concatenate([
                np.arange(addresses[index], addresses[index] + SENSORS[types[index]][2]) for index in sensors.numpy()
            ])
            wp.load_module(module=generated.module, device=data.sensordata.device, block_dim=BLOCK)
        channels = np.sort(np.concatenate(list(self.channels.values())))
        np.testing.assert_array_equal(channels, np.arange(data.sensordata.shape[1]))

    def substitute(self, kernel, kwargs):
        generated, sensors, _ = self.kernels[kernel]
        if kwargs["dim"] != (self.worlds, sensors.size) or kwargs.get("block_dim", BLOCK) != BLOCK:
            raise RuntimeError(f"Unexpected sensor launch geometry for {kernel.key}")
        return generated, dict(kwargs, inputs=[kwargs["inputs"][index] for index in self.input_index[kernel]])

    @contextmanager
    def replace(self):
        launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel in self.kernels:
                kernel, kwargs = self.substitute(kernel, kwargs)
            return launch(kernel, *args, **kwargs)

        with patch.object(wp, "launch", dispatch):
            yield


def verify(preamble, model, worlds):
    engine, data = gpu_data(model, self_contact_state(model), worlds)
    stage = SensorStage(engine, data, preamble)
    launch = wp.launch
    counts = dict.fromkeys((kernel.key for kernel in stage.kernels), 0)
    rng = np.random.default_rng(157)
    scratch = wp.empty_like(data.sensordata)

    def dispatch(kernel, *args, **kwargs):
        if kernel not in stage.kernels:
            return launch(kernel, *args, **kwargs)
        generated, options = stage.substitute(kernel, kwargs)
        output, = options["outputs"]
        wp.copy(scratch, output)
        launch(generated, *args, **dict(options, outputs=[scratch]))
        result = launch(kernel, *args, **kwargs)
        left, right = output.numpy(), scratch.numpy()
        channels = stage.channels[kernel]
        if not np.isfinite(right[:, channels]).all():
            raise RuntimeError(f"Nonfinite sensor readings for {kernel.key}")
        np.testing.assert_array_equal(right.view(np.uint32), left.view(np.uint32), err_msg=kernel.key)
        counts[kernel.key] += len(channels) * worlds
        return result

    with patch.object(wp, "launch", dispatch):
        for step in range(STEPS):
            if step % 4 == 0:
                wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
            mjw.step(engine, data)
        # The vendor rig leaves cutoff disabled. Exercise it without advancing the physics.
        wp.copy(engine.sensor_cutoff, wp.full(engine.sensor_cutoff.shape, 0.01, dtype=wp.float32))
        sensor.sensor_pos(engine, data)
        sensor.sensor_vel(engine, data)
        sensor.sensor_acc(engine, data, skip_rne_postconstraint=True)
    real = np.concatenate([channels for channels in stage.channels.values()])
    quats = model.sensor_adr[model.sensor_type == SensorType.FRAMEQUAT]
    quat_channels = (quats[:, None] + np.arange(4)[None, :]).ravel()
    active = np.setdiff1d(real, quat_channels)
    readings = data.sensordata.numpy()[:, active]
    if not all(counts.values()) or not (np.abs(readings) <= np.float32(0.01)).all() or not (readings > 0).any():
        raise RuntimeError("Expected exact publication from all three sensor phases and bounded real readings")
    return dict(worlds=worlds, steps=STEPS, threads=BLOCK, bit_exact_channels=counts)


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
