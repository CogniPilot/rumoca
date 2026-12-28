# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""External reference only. Exercise the pinned NablaPO window with open-loop actions."""

from dataclasses import replace
from importlib.metadata import version
from pathlib import Path
import sys

import jax
import jax.numpy as jnp
import numpy as np
from nablaengine import jax_ffi
from nablapo.config.loader import load_config
from nablapo.core.trainer import jax_setup
from nablapo.core.windows import make_window
from nablapo.physics import engine
from nablapo.tasks.g1 import dr as g1dr
from nablapo.tasks.joystick.env import JoystickEnv
from nablapo.tasks.tracking.task import scene_path


def pack(state):
    """A checkpoint starts at reset, with a single sensor frame repeated ten times."""
    dx, xi = state.dx, state.xi
    return jnp.concatenate([dx.qpos, dx.qvel, dx.qacc_warmstart, state.prev_a,
                            xi.friction[None], xi.enc_bias, xi.com, xi.kp, xi.delay[None],
                            xi.cmd, xi.mult, xi.phase[None], xi.since[None], jnp.ones(1),
                            xi.timers, xi.pcnt[None], state.ep[None], state.hist[-1]])


def stimuli(env, start, restart, done):
    """Record candidate draws independently of the timer and motion decisions under test."""
    dr = env.cfg.dr

    def one(key):
        next_key, kn, kp, kc, kt, kg = jax.random.split(key, 6)
        k1, k2 = jax.random.split(kp)
        push = g1dr.sample_push(k1, dr.push_vel, dr.push_yaw)
        timers = jnp.stack([env.hold_steps(kt), g1dr.sample_push_interval(k2, dr.push_steps)])
        return next_key, jnp.concatenate([env._noise(kn), push[:3], env.sample_cmd(kc),
                                           env.sample_mult(kg), timers])

    def draw(keys, end):
        after, values = jax.vmap(one)(keys)
        return jnp.where(end, restart, after), values

    return jax.lax.scan(draw, start, done)[1]


def run(env, physics, cfg, n, horizon, seed):
    # The actors return zero. Inject every proposed action through the original
    # delta input. The value probe is the root height offset in the critic frame.
    window = replace(cfg.learner.window, horizon=horizon, act_noise=0.)
    actor = lambda _, hist, goal: jnp.zeros((hist.shape[0], env.nu))
    critic = lambda _, obs: obs[:, 101]
    objective = make_window(env, window, cfg.learner.gamma, (actor, None, None), critic,
                            record_sym=True, eps=0.)
    k0, k1, k2, k3 = jax.random.split(jax.random.key(seed), 4)

    @jax.jit
    def reset(key):
        return jax.vmap(env.reset)(jax.random.split(key, n), jnp.zeros(n, jnp.int32))

    initial, restart = reset(k0), reset(k1)
    # Accelerate the first timer expiries and include time-limit resets even in short windows.
    lane = jnp.arange(n)
    timers = jnp.stack([1 + lane % 7, 1 + lane % 11], 1).astype(jnp.float32)
    initial = initial._replace(xi=initial.xi._replace(timers=timers),
                               ep=jnp.where(lane % 13 == 12, window.max_episode_steps - 1, 0))
    actions = 0.12 * jax.random.normal(k2, (horizon, n, env.nu))
    tables = {**env.tables(), "physics": {n: physics}}

    def loss(delta, state, fallback):
        return objective(None, None, (0., 1.), state, fallback, k3, tables, delta=delta)

    jax_ffi.read_diagnostics()
    (value, (last, outs)), gradient = jax.jit(jax.value_and_grad(loss, has_aux=True))(actions, initial, restart)
    gradient.block_until_ready()
    counts = jax_ffi.read_diagnostics()
    samples = stimuli(env, initial.key, restart.key, outs["done"])
    flags = jnp.stack([outs[k] for k in ("r", "term", "done", "v2", "symw")], -1)
    result = dict(initial=jax.vmap(pack)(initial), restart=jax.vmap(pack)(restart),
                  action=actions, draws=samples, critic=outs["cobs"], metrics=flags,
                  gradient=gradient, final=jax.vmap(pack)(last), hist=last.hist,
                  pelvis=last.xi.phist, loss=value)
    return result, counts


def main(out, n, horizon, seed):
    jax_setup()
    cfg = load_config(Path("configs/demos/joystick_early.toml"))
    env = JoystickEnv(cfg.task, scene_path())
    t = cfg.task
    physics = engine.make(env.m, [n], env.foot_pairs, env.torso_id, normal=t.engine_normal,
                          clamp_kv=t.engine_clamp_kv, engine=t.engine)[n]
    result, counts = run(env, physics, cfg, n, horizon, seed)
    for name, value in result.items():
        a = np.asarray(value, dtype="<f4")
        if not np.all(np.isfinite(a)):
            raise ValueError(f"nonfinite reference field {name}")
        a.tofile(out / f"{name}.bin")
    meta = {**physics.options, **{k: v for k, v in engine.info(physics).items() if v is not None}, **counts}
    for package in ("jax", "mujoco", "nablaengine"):
        meta[f"packages.{package}"] = version(package)
    meta.update({"task.recipe": "demos/joystick_early", "task.matmul": jax.config.jax_default_matmul_precision,
                 "worlds": n, "horizon": horizon, "seed": seed, "gamma": cfg.learner.gamma,
                 "episode": cfg.learner.window.max_episode_steps, "loss": float(result["loss"])})
    with (out / "window.tsv").open("x", encoding="utf-8") as f:
        print("key", "value", sep="\t", file=f)
        for k in sorted(meta):
            print(k, meta[k], sep="\t", file=f)


if __name__ == "__main__":
    main(Path(sys.argv[1]), *map(int, sys.argv[2:]))
