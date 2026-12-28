# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Comparison only. Run one native NablaPO policy window and record its inputs and outputs."""

from dataclasses import replace
from importlib.metadata import version
from pathlib import Path
import sys

import jax
import jax.numpy as jnp
import numpy as np
from nablaengine import jax_ffi
from nablapo.config.loader import load_config
from nablapo.core.critic import init_norm
from nablapo.core.trainer import actor_spec_for, jax_setup
from nablapo.core.windows import make_window
from nablapo.nets import actor as actor_net, critic as critic_net
from nablapo.physics import engine
from nablapo.tasks.joystick.env import JoystickEnv
from nablapo.tasks.tracking.task import scene_path

from joystick_window import pack, stimuli


def parameters(layers):
    return jnp.concatenate([x.reshape(-1) for w, b in layers for x in (w, b)])


def run(env, physics, cfg, n, horizon, seed, observe=None):
    learner = cfg.learner
    c = learner.critic
    spec = actor_spec_for(env, cfg)
    window = replace(learner.window, horizon=horizon)
    critic_fn = critic_net.make(learner.actor.precision, c.activation, c.norm)
    bound = env.max_reward * (1 - learner.gamma ** window.max_episode_steps) / (1 - learner.gamma)
    _, ka, kc = jax.random.split(jax.random.PRNGKey(seed), 3)
    policy = actor_net.init(ka, spec)
    value_net = critic_net.init(kc, env.obs.critic_dim, c.hidden, c.init, c.norm, c.out_scale)
    norm = init_norm(env.obs.critic_dim)
    # Side-channel observations only. The upstream step and objective are unchanged.
    env.aux_record = lambda s: jnp.concatenate([s.prev_a, s.xi.cmd, s.xi.mult], -1)
    objective = make_window(env, window, learner.gamma, actor_net.make(spec), critic_fn,
                            g_max=float(bound), record_sym=True, record_pre=True,
                            record_obs=True, record_aux=True, eps=c.norm_eps)
    k0, k1, _, k3 = jax.random.split(jax.random.key(seed), 4)

    @jax.jit
    def reset(key):
        return jax.vmap(env.reset)(jax.random.split(key, n), jnp.zeros(n, jnp.int32))

    initial, restart = reset(k0), reset(k1)
    # Accelerate the first timer expiries and include time-limit resets even in short windows.
    lane = jnp.arange(n)
    timers = jnp.stack([1 + lane % 7, 1 + lane % 11], 1).astype(jnp.float32)
    initial = initial._replace(xi=initial.xi._replace(timers=timers),
                               ep=jnp.where(lane % 13 == 12, window.max_episode_steps - 1, 0))
    tables = {**env.tables(), "physics": {n: physics}}

    def loss(delta, actor, critic, state, fallback, key):
        return objective(actor, critic, norm, state, fallback, key, tables, delta=delta)

    jax_ffi.read_diagnostics()
    zero = jnp.zeros((horizon, n, env.nu))
    window_grad = jax.jit(jax.value_and_grad(loss, has_aux=True))

    def replay():
        return window_grad(zero, policy, value_net, initial, restart, k3)

    (value, (last, outs)), gradient = replay()
    gradient.block_until_ready()
    counts = jax_ffi.read_diagnostics()
    noise = jax.vmap(lambda k: jax.random.normal(jax.random.fold_in(k, 7), (n, env.nu)))(
        jax.random.split(k3, horizon))
    samples = stimuli(env, initial.key, restart.key, outs["done"])
    # Sample the gait multipliers in the same XLA fusion as the trainer. Only a
    # timer expiry can consume them. Testing the timers stays on the native side.
    samples = samples.at[..., 96:102].set(outs["aux"][..., env.nu:])
    flags = jnp.stack([outs[k] for k in ("r", "term", "done", "v2", "symw")], -1)
    result = dict(initial=jax.vmap(pack)(initial), restart=jax.vmap(pack)(restart),
                  action=outs["aux"][..., :env.nu], draws=samples, critic=outs["cobs"], metrics=flags,
                  gradient=gradient, final=jax.vmap(pack)(last), hist=last.hist,
                  pelvis=last.xi.phist, loss=value, policy=outs["a_pi"], noise=noise,
                  goal=outs["goal"], pre=outs["cobs_pre"],
                  actor_weights=parameters(policy["enc"] + policy["dec"]),
                  critic_weights=parameters(value_net), bound=bound)
    if observe is not None:
        result.update(observe(env, cfg, seed, policy, value_net, norm, gradient, outs, replay))
    return result, counts


def main(out, n, horizon, seed, observe=None):
    jax_setup()
    cfg = load_config(Path("configs/demos/joystick_early.toml"))
    env = JoystickEnv(cfg.task, scene_path())
    t = cfg.task
    physics = engine.make(env.m, [n], env.foot_pairs, env.torso_id, normal=t.engine_normal,
                          clamp_kv=t.engine_clamp_kv, engine=t.engine)[n]
    result, counts = run(env, physics, cfg, n, horizon, seed, observe)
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
