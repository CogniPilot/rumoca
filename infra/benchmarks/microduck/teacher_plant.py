# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Advance Pollen's live Velocity2 state with the compiled Rumoca plant."""

import torch
import warp as wp

import backlash_broadphase
import backlash_constraint
import backlash_newton
from backlash_bindings import Bindings, MOVING


def check_sensors(model):
    """Check the exact site, body and contact projections used by BacklashSensors."""
    from mujoco import mjtSensor as sensor

    imu = model.nsite - 7
    expected = [sensor.mjSENS_FRAMEQUAT, sensor.mjSENS_GYRO, sensor.mjSENS_GYRO,
                sensor.mjSENS_VELOCIMETER, sensor.mjSENS_ACCELEROMETER,
                sensor.mjSENS_SUBTREEANGMOM] + [sensor.mjSENS_CONTACT]*5
    if (imu < 0 or model.site_bodyid[imu] != 2 or model.nsensordata != 28
            or model.sensor_type.tolist() != expected
            or model.sensor_adr.tolist() != [0, 4, 7, 10, 13, 16, 19, 20, 23, 24, 27]
            or model.sensor_objid.tolist() != [imu]*5+[2, 1803, 1803, 1849, 1849, 2]
            or model.sensor_refid.tolist() != [-1]*6+[1, 1, 1, 1, 2]
            or model.sensor_intprm[6:].tolist() != [[1, 3, 1], [2, 3, 1]]*2+[[1, 0, 1]]):
        raise ValueError("Unexpected Velocity2 sensor layout")


class Velocity2Plant:
    def __init__(self, sim, tick):
        check_sensors(sim.mj_model)
        self.handle = None
        self.tick = tick
        self.ticks = self.refreshes = 0
        self.bindings = b = Bindings.from_sim(sim)
        state = sim.wp_data
        for stage in (backlash_broadphase, backlash_constraint, backlash_newton):
            b.model.update(stage.model_arrays(sim.wp_model))
        backlash_broadphase.allocate(b, contacts=True)
        backlash_constraint.allocate(b, state)
        backlash_newton.allocate(b, state)
        for name in ("ncollision", "nacon", "sensordata"):
            b.data[name] = wp.to_torch(getattr(state, name))
        self.peak_rows = b.data["nefc"].new_zeros(())
        self.poses = [(wp.to_torch(getattr(state, key))[:, -count:], b.data[key])
                      for key, count in MOVING.items()]

    def advance(self, refresh):
        if not self.handle or torch.cuda.current_stream().cuda_stream != 0:
            raise RuntimeError("Plant invoked outside a synchronized training decision")
        if self.tick(self.handle, int(refresh)):
            raise RuntimeError("Velocity2 CUDA graph submission failed")
        for target, source in self.poses:
            target.copy_(source)
        torch.maximum(self.peak_rows, self.bindings.data["nefc"].max(), out=self.peak_rows)
        if refresh:
            self.refreshes += 1
        else:
            self.ticks += 1
