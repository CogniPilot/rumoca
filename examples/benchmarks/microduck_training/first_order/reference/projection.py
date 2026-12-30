# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Capture independent one-step and eight-step BAM VJPs, including reset boundaries."""

import jax
import jax.numpy as jnp
import numpy as np

from nablaengine.envs.env import TaskState
from nablapo.tasks.bench.env import BenchState
from nablapo.core.tree import select

import fixture


def pack(s):
    return dict(qpos=s.qpos, qvel=s.qvel, warm=s.warm, act=s.aux["act"], previous=s.aux["previous"])


def unpack(x, ages):
    s = TaskState(x["qpos"], x["qvel"], x["warm"], ages, dict(act=x["act"], previous=x["previous"]))
    return BenchState(s, jnp.zeros_like(ages))


def step(env, s, raw):
    obs, _ = env.policy_obs(s)
    after = env.batch_step(s, raw)
    reward, _ = env.reward(s, after, raw)
    return after, dict(**pack(after.ts), reward=reward, obs=obs)


def projection(env, s, raw, seeds):
    def evaluate(x, u):
        return step(env, unpack(x, s.ep), u)[1]

    result, pull = jax.vjp(evaluate, pack(s.ts), raw)
    ds, du = pull(seeds)
    return result, dict(**ds, raw=du)


def rows(env, x, ages, actions):
    reset = env.batch_reset(None, len(ages))

    def body(s, u):
        next_state, y = step(env, s, u)
        done = env.terminated(next_state) | env.truncated(next_state)
        return select(done, reset, next_state), y

    final, y = jax.lax.scan(body, unpack(x, ages), actions)
    return dict(**pack(final.ts), reward=y["reward"], obs=y["obs"])


def directions(y, rng):
    seed = {k: jnp.array(rng.normal(0., .1, v.shape), jnp.float32) for k, v in y.items()}
    seed["warm"] = jnp.zeros_like(y["warm"])
    return seed


def solver(env, s, action, y, seed):
    """Check bare solver vs taped and differentiated paths before trusting projections."""
    from nablaengine import jax_ffi as ffi
    state = s.ts
    n = state.qpos.shape[0]
    friction, com = jnp.full((n,), env.task.friction), jnp.zeros((n, 3))
    args = (state.qpos, state.qvel, state.warm, env.task.ctrl(action), friction, com)
    plain = ffi.forward(*args, iterations=10, substeps=4, act=state.aux["act"])
    taped = ffi.forward(*args, iterations=10, substeps=4, act=state.aux["act"], tape=True)
    for i, name in enumerate(("qpos", "qvel", "warm", "act")):
        if not np.array_equal(plain[i], taped[i]) or not np.array_equal(plain[i], y[name]):
            raise ArithmeticError(f"taped/untaped adjoint mismatch in {name}")
    if not np.array_equal(plain[4], taped[4]) or not np.array_equal(plain[3][:, -2:], state.aux["act"][:, -2:]):
        raise ArithmeticError("inconsistent solver metadata or supply state")
    if np.any(np.asarray(plain[4])[:, 3] != 0):
        raise ArithmeticError(f"unsupported BAM state {plain[4]}")
    *_, info = ffi.backward(taped[-1], friction, com, seed["qpos"], seed["qvel"], substeps=4,
                            clamp_kv=1, normal=0, act=state.aux["act"], g_act=seed["act"])
    if np.any(info):
        raise ArithmeticError(f"adjoint status {info}")
    return plain[4]


def capture(env, seed, audit=solver):
    rng = np.random.default_rng(seed)
    x = fixture.initial(env.task.q0, env.task.a0)
    x = jax.tree.map(lambda a: jnp.array(a, jnp.float32), x)
    ages = jnp.array([0, 0, 248, 0], jnp.int32)
    actions = jnp.array(fixture.inputs())
    reset = env.batch_reset(None, len(ages))
    s, frames = unpack(x, ages), []
    for raw in actions:
        action = env.applied(raw)
        after, y = step(env, s, raw)
        seeds = directions(y, rng)
        y_vjp, g = projection(env, s, raw, seeds)
        for name, value in y_vjp.items():
            np.testing.assert_allclose(y[name], value, atol=2e-6, rtol=2e-6, err_msg=name)
        act_only = {k: v if k == "act" else jnp.zeros_like(v) for k, v in seeds.items()}
        _, ga = projection(env, s, raw, act_only)
        fallen = env.terminated(after)
        done = fallen | env.truncated(after)
        frames.append(dict(state=pack(s.ts), age=s.ep, raw=raw, action=action, ctrl=env.task.ctrl(action),
                           obs=y["obs"], next=pack(after.ts), reward=y["reward"], fallen=fallen, done=done,
                           seed=seeds, vjp=g, act_only_vjp=ga, info=audit(env, s, action, y, seeds)))
        s = select(done, reset, after)

    y, pull = jax.vjp(lambda x, u: rows(env, x, ages, u), x, actions)
    seed_rows = directions(y, rng)
    ds, du = pull(seed_rows)
    return dict(frames=frames, time_limit=fixture.LIMIT, command=fixture.COMMAND,
                rollout=dict(final=y, seed=seed_rows, vjp=dict(**ds, raw=du)))
