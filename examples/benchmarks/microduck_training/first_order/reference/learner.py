# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Untimed one-update diagnostics using upstream ∇PO windows, targets, optimizers and critic."""

import jax
import jax.numpy as jnp
import numpy as np

from nablapo.core import checkpoint, critic, targets, windows
from nablapo.core.optim.adam import adam
from nablapo.core.trainer import actor_optimizer, actor_spec_for
from nablapo.nets import actor as actor_net, critic as critic_net

import fixture
from projection import pack
from replay import initial


def _actor_update(cfg, env, pi, fn, crit_fn):
    learner = cfg.learner
    c, w, t, n = learner.critic, learner.window, learner.targets, learner.num_envs
    actor_step = actor_optimizer(learner.optim, t.lr, t.eps)
    buf = targets.init_buffer(t, w.horizon, n, env.obs.hist_dim, env.obs.goal_dim, env.action_dim,
                              actor_step.init(pi))
    fit = targets.make_update(t, w.horizon, n, w.cot_clip, learner.schedule.decay_steps,
                              env.action_scale, fn[0], actor_step)
    window = windows.make_window(env, w, learner.gamma, fn, crit_fn, record_pre=True,
                                 record_obs=True, eps=c.norm_eps)

    @jax.jit
    def update(pi, buf, v, norm, start, reset, kw, kt):
        value_grad = jax.value_and_grad(window, argnums=(8, 7), has_aux=True)
        ((loss, (last, rows)), (g, _)) = value_grad(
            pi, v, norm, start, reset, kw, {}, jnp.zeros(2), jnp.zeros((w.horizon, n, env.action_dim)))
        trained, newbuf, mse, stats = fit(pi, buf, g, rows, kt)
        details = dict(last=pack(last.ts), age=last.ep, action_loss_gradient=g, loss=loss, regression_loss=mse,
                       targets=newbuf["tgt"][0], weights=newbuf["w"][0], clip_stats=stats)
        return trained, rows, details

    return update, buf


def _critic_update(cfg, env, crit_fn, v, norm, rows, key):
    learner = cfg.learner
    c, op = learner.critic, learner.optim
    optim = adam(op.lr if c.lr < 0 else c.lr, c.b1, c.b2, c.grad_clip, 0.)
    fit = critic.make_fit(c, learner.gamma, crit_fn, optim)
    trained, _, loss, target, quality = jax.jit(fit)(v, optim.init(v), norm, rows, key)

    @jax.jit
    def stats(norm, x):
        return critic.update_norm(norm, x.reshape(-1, env.obs.critic_dim), c.norm_rate, c.norm_kind)

    norm = stats(norm, rows["cobs_pre"])
    return trained, norm, dict(loss=loss, targets=target, quality=quality)


def _compare(arrays, name, tree):
    saved = checkpoint.restore(arrays, name, tree)
    errors = []
    for x, y in zip(jax.tree.leaves(tree), jax.tree.leaves(saved), strict=True):
        np.testing.assert_allclose(x, y, rtol=2e-5, atol=2e-6, equal_nan=False, err_msg=name)
        errors.append(float(np.max(np.abs(x - y))))
    return max(errors)


def capture(cfg, env, model, out):
    """Compare a diagnostic replay, with additional returned intermediates, against a full upstream checkpoint."""
    if cfg.run.updates != 1 or cfg.learner.schedule.decay_steps != 0:
        raise ValueError("expected a single constant-rate update")
    data = initial(cfg, model)
    fixture.dump(out / "initial.json", data)
    pi, v, norm = data["actor"], data["critic"], data["norm"]
    c = cfg.learner.critic
    fn = actor_net.make(actor_spec_for(env, cfg, "mlp"))
    crit_fn = critic_net.make(cfg.learner.actor.precision, c.activation, c.norm)
    reset = env.batch_reset(None, cfg.learner.num_envs)
    start = env.with_age(reset, data["ages"])
    update, buf = _actor_update(cfg, env, pi, fn, crit_fn)
    new_pi, rows, path = update(pi, buf, v, norm, start, reset, data["window_key"], data["regression_key"])
    new_v, new_norm, values = _critic_update(cfg, env, crit_fn, v, norm, rows, data["critic_key"])
    new_pi = {**new_pi, "obs_norm": new_norm[:2]}
    rows = {k: v.astype(jnp.float32) if getattr(v, "dtype", None) == jnp.bfloat16 else v for k, v in rows.items()}
    arrays, meta = checkpoint.read(out / "ckpt/full_000001.npz")
    if meta["update"] != 1 or meta["env_steps"] != cfg.learner.num_envs * cfg.learner.window.horizon:
        raise ValueError("checkpoint transition count mismatch")
    trained = dict(actor=new_pi, critic=new_v, cnorm=new_norm)
    errors = {k: _compare(arrays, k, v) for k, v in trained.items()}
    fixture.dump(out / "update.json", dict(rows=rows, policy=path, value=values, **trained,
                                           checkpoint_max_abs=errors))
