# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Compare the generated servo against each live write in the pinned Pollen task.

Run live_servo.py walking_servo.cubin --worlds 16 --ticks 12 in the 5cb94acc
environment. The diagnostic observes the stock computation and returns its
original result. Only the independent CUDA state advances on the Rumoca side.

Motor table columns in target order (zero-based qpos 7..21, qvel 6..20):
kt, R, current_limit, error_gain, max_pwm, friction_base, friction_stribeck,
dtheta_stribeck, alpha, friction_viscous, load_friction_external,
load_friction_motor, load_friction_external_stribeck, load_friction_motor_stribeck,
load_friction_external_quad, load_friction_motor_quad. The values come from
capture_walking_contact.servo_parameters, including both gear ratios.

Initialize control and delay to zero. MicroDuckServoSupply takes two unit
draws per world (voltage, drop). MicroDuckLiveServo takes a new integer lag per
world per write and a unit friction draw only for reset worlds. Supply, raw
control and delay [world, joint, newest..oldest] persist. Constraint and dry
are the full generalized force and the reduced joint friction contribution
from the previous solve. Always use active FRICTION_DOF rows and scatter
by DOF ID because the row assignment may change on every solve.
"""

import argparse
from contextlib import closing, nullcontext
import ctypes as c
from importlib.metadata import version
import json
import os
from pathlib import Path
from unittest.mock import patch

import torch

from capture_walking_contact import servo_parameters
from evaluate import FLAT_WALKING


def require_bits(label, expected, actual):
    if expected.shape != actual.shape or expected.dtype != torch.float32 or actual.dtype != torch.float32:
        raise ValueError(f"{label}: expected matching float32 arrays, got {expected.shape} vs {actual.shape}")
    left, right = expected.contiguous().view(torch.int32), actual.contiguous().view(torch.int32)
    different = (left != right) | ~torch.isfinite(expected)
    if different.any():
        at = tuple(different.nonzero()[0].tolist())
        a, b = left[at].item() & 0xffffffff, right[at].item() & 0xffffffff
        raise AssertionError(
            f"{label}: {different.sum().item()} mismatches, first at {at}, "
            f"reference {expected[at].item():.9g} ({a:08x}), Rumoca {actual[at].item():.9g} ({b:08x})"
        )
    return expected.numel()


class Kernels:
    """Test-only driver binding on PyTorch's stream."""

    def __init__(self, path, worlds):
        self.worlds = worlds
        self.status = torch.zeros(1, dtype=torch.int32, device="cuda:0")
        self.driver = c.CDLL("libcuda.so.1")
        self.module = c.c_void_p()
        self.call("cuModuleLoad", c.byref(self.module), os.fsencode(path))

    def close(self):
        torch.cuda.synchronize()
        self.call("cuModuleUnload", self.module)

    def call(self, name, *args):
        status = getattr(self.driver, name)(*args)
        if status:
            message = c.c_char_p()
            self.driver.cuGetErrorString(status, c.byref(message))
            raise RuntimeError(f"{name}: {message.value!r}")

    def launch(self, name, arrays, *scalars):
        kernel = c.c_void_p()
        self.call("cuModuleGetFunction", c.byref(kernel), self.module, name.encode())
        values = []
        for array, shape, *kind in arrays:
            dtype = kind[0] if kind else torch.float32
            if array.device != self.status.device or array.shape != shape or array.dtype != dtype:
                raise ValueError(f"{name} plane {len(values)} expected CUDA {dtype} {shape}, got {array.shape}")
            if not array.is_contiguous():
                raise ValueError(f"{name} plane {len(values)} is strided")
            values.append(c.c_void_p(array.data_ptr()))
        values += [c.c_void_p(self.status.data_ptr()), c.c_uint(self.worlds)]
        values += [c.c_uint(i) for i in scalars]
        args = (c.c_void_p * len(values))(*(c.addressof(value) for value in values))
        self.call(
            "cuLaunchKernel", kernel, (self.worlds + 127) // 128, 1, 1, 128, 1, 1, 0,
            c.c_void_p(torch.cuda.current_stream().cuda_stream), args, None,
        )
        if error := self.status.item():
            raise RuntimeError(f"{name} returned status {error}")


def check_contract(env, servo):
    cfg = servo.cfg
    action = env.action_manager.get_term("joint_pos")
    if (env.cfg.decimation != 4 or env.action_manager.total_action_dim != 15
            or action.target_ids.tolist() != list(range(15)) or action.cfg.clip is not None
            or action.cfg.scale != 1.0 or not action.cfg.use_default_offset):
        raise ValueError("Expected the Pollen flat joint position task")
    if (cfg.delay_min_lag, cfg.delay_max_lag, cfg.delay_hold_prob, cfg.delay_update_period) != (3, 6, 0, 0):
        raise ValueError("Expected fresh 3..6 write lags")
    if cfg.vin_range != (6.5, 8.2) or cfg.vin_drop_gain_range != (0.0, 0.2):
        raise ValueError("Expected Pollen voltage and resistance distributions")
    return action.offset.contiguous()


def supply_state(servo):
    voltage = servo.vin_tensor
    return torch.cat((
        voltage, torch.full_like(voltage, servo.cfg.vin_min), servo.vin_drop_gain,
        torch.full_like(voltage, servo._base_kp), servo.kp_scale, servo.kd_scale, servo.friction_scale,
    ), dim=1)


def replay_generator():
    """Clone the exact pre-draw state, without consuming the stock stream."""
    return torch.Generator(device="cuda:0").set_state(torch.cuda.get_rng_state())


class Comparison:
    def __init__(self, env, kernels, startup):
        self.env, self.kernels = env, kernels
        self.robot = env.scene["robot"]
        self.servo, = self.robot.actuators
        self.home = check_contract(env, self.servo)
        self.motor = torch.as_tensor(servo_parameters(self.servo), device=env.device)
        self.compute = self.servo.compute
        self.reset_scale = self.servo.reset_friction_scale
        self.calls = self.refreshes = self.partial = 0
        self.observed_lags = set()

        n = kernels.worlds
        def plane(*dims):
            return torch.zeros((n, *dims), device=env.device, dtype=torch.float32)

        self.control, self.delay = plane(15), plane(15, 6)
        self.friction, self.damping = plane(21), plane(21)
        self.target, self.load, self.supply = plane(15), plane(), plane(7)
        self.mask = torch.zeros(n, device=env.device, dtype=torch.int32)
        self.friction_unit = plane()
        draws = torch.cat([torch.rand((n, 1), device=env.device, generator=startup) for _ in range(2)], dim=1)
        kernels.launch("MicroDuckServoSupply", [(draws, (n, 2)), (self.supply, (n, 7))])
        self.count = require_bits("startup", supply_state(self.servo), self.supply)

    def on_reset(self, ids):
        self.reset_scale(ids)
        # Pollen's reset event draws once after restoring the nominal scale.
        self.mask[ids] = 1
        self.friction_unit[ids] = torch.rand(
            (len(ids), 1), device=self.env.device, generator=replay_generator(),
        ).flatten()

    def launch(self, refresh):
        servo = self.servo
        read, data = servo._as_tensor, servo._data
        n = self.kernels.worlds
        joints, dofs = (n, 15), (n, 21)
        lag = servo._delay_buffer.current_lags.to(torch.int32)
        self.observed_lags.update(lag.unique().tolist())
        dry = servo._dof_friction_force(21)[:, 6:].contiguous()
        self.kernels.launch("MicroDuckLiveServo", [
            (self.motor, (15, 16)), (self.supply, (n, 7)),
            (self.env.action_manager.action, joints), (self.home, joints),
            (self.robot.data.encoder_bias, joints), (read(data.qpos), (n, 22)),
            (read(data.qvel), dofs), (read(data.qfrc_actuator), dofs),
            (read(data.qfrc_bias), dofs), (read(data.qfrc_constraint), dofs), (dry, joints),
            (lag, (n,), torch.int32), (self.mask, (n,), torch.int32), (self.friction_unit, (n,)),
            (self.delay, (n, 15, 6)), (self.control, joints), (self.friction, dofs),
            (self.damping, dofs), (self.target, joints), (self.load, (n,)),
        ], refresh)

    def checked(self, cmd):
        count = int(self.mask.sum().item())
        self.calls += 1
        self.refreshes += count > 0
        self.partial += 0 < count < self.kernels.worlds
        self.launch(int(count > 0))
        self.mask.zero_()
        servo = self.servo
        ring = servo._delay_buffer._buffer
        frames = torch.stack([ring._buffer[(ring._pointer - j) % 7] for j in range(6)], dim=-1)
        load = servo._prev_motor_torque.abs().sum(dim=-1)
        expected = self.compute(cmd)
        model = servo._mjwarp_model
        for field, stock, actual in (
            ("supply", supply_state(servo), self.supply),
            ("delay", frames, self.delay),
            ("target", cmd.position_target, self.target),
            ("load", load, self.load),
            ("control", expected, self.control),
            ("friction", servo._as_tensor(model.dof_frictionloss)[:, 6:], self.friction[:, 6:]),
            ("damping", servo._as_tensor(model.dof_damping)[:, 6:], self.damping[:, 6:]),
        ):
            self.count += require_bits(f"write {self.calls} {field}", stock, actual)
        return expected

    def run(self, ticks):
        n = self.kernels.worlds
        generator = torch.Generator(device=self.env.device).manual_seed(981)
        with patch.object(self.servo, "compute", self.checked), patch.object(
            self.servo, "reset_friction_scale", self.on_reset,
        ):
            self.env.reset()
            for step in range(ticks):
                if step == ticks // 2:
                    self.env.reset(env_ids=torch.arange(0, n, 2, device=self.env.device))
                actions = torch.randn((n, 15), device=self.env.device, generator=generator)
                self.env.step(actions)
        if self.calls != 4*ticks + self.refreshes or self.refreshes < 2 or (n > 1 and not self.partial):
            raise RuntimeError("Missing an initial, partial-reset or substep write")
        return dict(
            task=FLAT_WALKING, worlds=n, control_ticks=ticks, writes=self.calls, refreshes=self.refreshes,
            partial_resets=self.partial, lags=sorted(self.observed_lags), compared_floats=self.count,
            differing_bits=0,
        )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("cubin", type=Path)
    parser.add_argument("--worlds", type=int, default=16)
    parser.add_argument("--ticks", type=int, default=12)
    parser.add_argument("--batched-put-data", action="store_true")
    args = parser.parse_args()
    if not 0 < args.worlds < 2**32 // 90 or args.ticks < 2:
        parser.error("expected a positive world count and at least two decisions")

    from initial_worlds import batched_put_data
    from mjlab.scripts import train
    from mjlab_microduck.actuator.friction_dr_bam import FrictionDRBamActuator

    expected = {"mujoco-warp": "3.8.1", "mjlab": "1.3.0", "better-actuator-models": "1.0.1"}
    for package, pin in expected.items():
        if version(package) != pin:
            raise ValueError(f"Expected {package} {pin}, got {version(package)}")

    config = train.TrainConfig.from_task(FLAT_WALKING)
    config.env.scene.num_envs = args.worlds
    config.env.seed = 42
    torch.manual_seed(42)
    initialize = FrictionDRBamActuator.initialize
    startup = []

    def observe_initialization(*params, **kwargs):
        startup.append(replay_generator())
        return initialize(*params, **kwargs)

    with patch.object(FrictionDRBamActuator, "initialize", observe_initialization), (
        batched_put_data() if args.batched_put_data else nullcontext()
    ):
        env = train.ManagerBasedRlEnv(cfg=config.env, device="cuda:0")
    with closing(env), closing(Kernels(args.cubin, args.worlds)) as kernels:
        draws, = startup
        print(json.dumps(Comparison(env, kernels, draws).run(args.ticks)))


if __name__ == "__main__":
    main()
