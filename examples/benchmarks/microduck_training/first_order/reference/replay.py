# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Materialize the first update's random draws from the pinned upstream trainer."""

from jax import random as rng
import jax.numpy as jnp
from nablapo.core import critic as values
from nablapo.core.trainer import actor_spec_for
from nablapo.nets import actor, critic
from nablapo.tasks.bench.env import BenchEnv

from walking import Walking


def initial(cfg, model):
    # No solver is loaded. BenchEnv reads the 14-joint task's layout and action range.
    env = BenchEnv(Walking, cfg.task)
    l = cfg.learner
    c, w, t, n = l.critic, l.window, l.targets, l.num_envs
    spec = actor_spec_for(env, cfg, "mlp")
    key, ka, kc = rng.split(rng.PRNGKey(cfg.run.seed), 3)
    pi = actor.init(ka, spec)
    v = critic.init(kc, env.obs.critic_dim, c.hidden, c.init, c.norm, c.out_scale)
    key, kr = rng.split(rng.fold_in(key, 0))
    ages = rng.randint(rng.fold_in(kr, 1), (n,), 0, w.max_episode_steps)
    _, policy_key, value_key = rng.split(key, 3)
    window_key = rng.split(policy_key)[1]
    noise = jnp.stack([w.act_noise * rng.normal(rng.fold_in(k, 7), (n, env.action_dim))
                       for k in rng.split(window_key, w.horizon)])
    samples = []
    for k in rng.split(rng.fold_in(policy_key, 2), t.steps):
        _, rows, lanes = rng.split(k, 3)
        ti = rng.randint(rows, (t.batch,), 0, w.horizon)
        ei = rng.randint(lanes, (t.batch,), 0, n)
        samples.append(ti * n + ei)
    permutation = rng.permutation(rng.split(value_key, c.epochs)[0], w.horizon * n)
    return dict(seed=cfg.run.seed, worlds=n, actor=pi, critic=v, norm=values.init_norm(env.obs.critic_dim),
                ages=ages, noise=noise, actor_indices=samples, critic_indices=permutation,
                window_key=window_key, regression_key=rng.fold_in(policy_key, 2), critic_key=value_key,
                q0=model[3], act0=model[6])
