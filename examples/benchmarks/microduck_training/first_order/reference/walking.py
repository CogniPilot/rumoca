# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""External task adapter for the stock NablaPO BenchEnv and BAM-enabled NablaEngine."""

from dataclasses import dataclass

import jax.numpy as jnp
import numpy as np
from nablaengine.envs.env import TaskState
from nablapo.config.schema import opt
from nablapo.tasks.bench.config import BenchConfig
from nablapo.tasks.bench.task import BenchTask

import fixture


@dataclass(frozen=True)
class WalkingConfig(BenchConfig):
    family: str = opt("microduck", "task family", choices=("microduck",))


def rotation(q):
    """Same polynomial and off-unit extension as Rumoca.LieGroups.SO3.Quat.to_DCM."""
    a, b, c, d = q[:, 3:7].T
    return jnp.stack((
        a*a+b*b-c*c-d*d, 2*(b*c-a*d), 2*(b*d+a*c),
        2*(b*c+a*d), a*a-b*b+c*c-d*d, 2*(c*d-a*b),
        2*(b*d-a*c), 2*(c*d+a*b), a*a-b*b-c*c+d*d,
    ), axis=-1).reshape((-1, 3, 3))


def tracking(state, command):
    rot = rotation(state.qpos)
    velocity = jnp.sum(rot * state.qvel[:, :3, None], axis=1)
    twist = jnp.concatenate((velocity[:, :2], state.qvel[:, 5:6]), axis=-1)
    return twist - jnp.asarray(command), rot[:, 2, 2]


class Walking:
    """Vectorized implementation of the adapted 14-joint FlatWalking contract."""

    nu = fixture.NU
    obs_dim = 9 + 3 * nu
    control_dt = fixture.DT
    time_limit = fixture.LIMIT
    max_reward = 6 * control_dt
    action_high = np.ones(nu, dtype=np.float32)
    action_low = -action_high

    def __init__(self, model, command, ffi):
        m, pairs, com, q0, sub, servo, a0, self.assets = model
        self.info = ffi.init(model=m, foot_pairs=pairs, com_body=com, actuator=servo)
        self.physics = ffi.make_step(iterations=m.opt.iterations, substeps=sub, clamp_kv=1, normal=0)
        self.q0, self.a0, self.command = (jnp.asarray(x, jnp.float32) for x in (q0, a0, command))
        self.friction = np.float32(m.pair_friction[pairs[0], 0])

    def reset(self, key, n):
        q = jnp.broadcast_to(self.q0, (n, 21))
        zero = jnp.zeros((n, 20), jnp.float32)
        aux = dict(act=jnp.broadcast_to(self.a0, (n, 42)), previous=jnp.zeros((n, self.nu)))
        return TaskState(q, zero, zero, jnp.zeros(n, jnp.int32), aux)

    def obs(self, s):
        cmd = jnp.broadcast_to(self.command, (s.qpos.shape[0], 3))
        return jnp.concatenate((cmd, s.qvel[:, 3:6], -rotation(s.qpos)[:, 2],
                                s.qpos[:, 7:] - self.q0[7:], .05 * s.qvel[:, 6:], s.aux["previous"]), axis=-1)

    def ctrl(self, action):
        return self.q0[7:] + .5 * action

    def step(self, s, action):
        n = s.qpos.shape[0]
        q, v, warm, act = self.physics(s.qpos, s.qvel, s.warm, self.ctrl(action),
                                       jnp.full((n,), self.friction), jnp.zeros((n, 3)), s.aux["act"])
        return TaskState(q, v, warm, s.t + 1, dict(act=act, previous=action))

    def terminated(self, s):
        return (s.qpos[:, 2] < .11812345278128612 / 2) | (rotation(s.qpos)[:, 2, 2] < .6)

    def reward(self, s, action, prev):
        e, up = tracking(s, self.command)
        horizontal = 2 * jnp.exp(-jnp.sum(e[:, :2] ** 2, axis=1) / .1)
        yaw = 2 * jnp.exp(-e[:, 2] ** 2 / .5)
        upright = 2 * jnp.exp(-(1 - up) ** 2 / .05)
        motion = .05 * jnp.sum(s.qvel[:, 3:5] ** 2, axis=1)
        change = .1 * jnp.sum((action - prev.aux["previous"]) ** 2, axis=1)
        return self.control_dt * (horizontal + yaw + upright - motion - change) - self.terminated(s), {}


def register(model):
    from nablaengine import jax_ffi
    from nablapo.tasks import registry

    class MicroDuck(BenchTask):
        name = "microduck"
        Config = WalkingConfig

        def make_task(self):
            if self.cfg.squash != "tanh" or self.cfg.clamp_grad != "none":
                raise ValueError("expected the smooth tanh policy with no surrogate")
            return Walking(model, fixture.COMMAND, jax_ffi)

        def evaluator(self, protocol, ctx):
            raise ValueError("use offline evaluation with the same tanh map as training")

    registry.register(MicroDuck.name, MicroDuck)
    return MicroDuck
