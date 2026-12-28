# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Comparison only. Exercise the upstream learners on a recorded feedback window."""

from functools import partial
from pathlib import Path
import sys
from time import perf_counter_ns

import jax
import jax.numpy as jnp
from nablapo.core import critic, ema, targets, trainer
from nablapo.core.tree import ema_update
from nablapo.nets import actor as actor_net, critic as critic_net

from joystick_policy import main, parameters
from nablapo_regression import adam, sample_ids


def flat_actor(actor):
    return parameters(actor["enc"] + actor["dec"])


def update(env, cfg, seed, actor, value, norm, gradient, outs, replay,
           *, path, repeats):
    """Keep update keys disjoint from reset, action and environment streams."""
    learner = cfg.learner
    t, c, op, s = learner.targets, learner.critic, learner.optim, learner.schedule
    h, n, actions = gradient.shape
    if (not t.enabled or t.steps_early or t.windows != 1 or t.clip_to_range or op.mup_scale
            or learner.window.group_stats or c.epochs_late or c.state != "pre"
            or c.norm_source != "post" or h * n % c.minibatches):
        raise ValueError("expected the joystick demo with evenly divided critic minibatches")
    ka, kc = jax.random.split(jax.random.fold_in(jax.random.PRNGKey(seed), 23))
    action_fn = actor_net.make(trainer.actor_spec_for(env, cfg))[0]
    actor_rate = trainer.policy_schedule(s, t.lr, t.steps)
    opt = trainer.actor_optimizer(op, actor_rate, eps=t.eps)
    mirror = env.mirror()
    buf = targets.init_buffer(t, h, n, env.obs.hist_dim, env.obs.goal_dim, actions, opt.init(actor), 0)
    fit = targets.make_update(t, h, n, learner.window.cot_clip, s.decay_steps, env.action_scale,
                              action_fn, opt, s.decay_start, mirror, 1, actor_rate, None)
    fit, average = jax.jit(fit), jax.jit(ema_update)
    decay = jnp.float32(ema.decay_at(learner.ema, 0))
    after, batch, actor_loss, _ = fit(actor, buf, gradient, outs, ka)
    averaged = average(actor, after, decay)
    state = adam(batch["opt"])
    result = dict(actor_after=flat_actor(after), actor_average=flat_actor(averaged),
                  actor_first=flat_actor(state.mu), actor_second=flat_actor(state.nu),
                  actor_loss=actor_loss, actor_ids=sample_ids(t, h, n, ka),
                  actor_rates=jax.vmap(actor_rate)(jnp.arange(t.steps)),
                  target=batch["tgt"][0], live=batch["w"][0], scale=env.action_scale)
    for name, fn, width in (("history_map", mirror.hist, env.obs.hist_dim),
                            ("goal_map", mirror.goal, env.obs.goal_dim),
                            ("action_map", mirror.action, actions)):
        result[name] = fn(jnp.arange(1, width + 1, dtype=jnp.float32))

    steps = c.epochs * c.minibatches
    rate = trainer.lr_schedule(s, op.lr if c.lr < 0 else c.lr, steps, trainer.critic_floor(s))
    optimizer = trainer.adam(rate, c.b1, c.b2, op.global_clip if c.grad_clip < 0 else c.grad_clip, 0.0)
    apply = critic_net.make(learner.actor.precision, c.activation, c.norm)
    fit_value = critic.make_fit(c, learner.gamma, apply, optimizer)
    fit_value, initial = jax.jit(fit_value), optimizer.init(value)
    learned, st, loss, returns, quality = fit_value(value, initial, norm, outs, kc)
    state = adam(st)
    keys = jax.random.split(kc, c.epochs)
    # Keep the precise upstream permutations. Each epoch visits each example once.
    ids = jax.vmap(lambda k: jax.random.permutation(k, h * n))(keys)
    normalize = jax.jit(lambda x: critic.update_norm(norm, x, c.norm_rate, c.norm_kind))
    stats = normalize(outs["cobs"].reshape(h * n, -1))
    result.update(critic_after=parameters(learned), critic_first=parameters(state.mu),
                  critic_second=parameters(state.nu), critic_targets=returns,
                  critic_rates=jax.vmap(rate)(jnp.arange(steps)), critic_ids=ids, critic_loss=loss,
                  quality=quality, norm_after=jnp.stack(stats[:2]))
    if repeats:
        # Replay the exact same immutable update. Exclude the oracle's validation,
        # file writes, initial state generation and compilation from wall time.
        def once():
            window, bar = replay()
            observations = window[1][1]
            actor_out = fit(actor, buf, bar, observations, ka)
            value_out = fit_value(value, initial, norm, observations, kc)
            moments = normalize(observations["cobs"].reshape(h * n, -1))
            jax.block_until_ready((window, bar, actor_out, value_out, moments,
                                   average(actor, actor_out[0], decay)))

        jax.block_until_ready(result)
        once()
        with path.open("x", encoding="utf-8") as stream:
            print("repeat\telapsed_ns", file=stream)
            for i in range(repeats):
                start = perf_counter_ns()
                once()
                elapsed = perf_counter_ns() - start
                print(i, elapsed, sep="\t", file=stream)
    return result


if __name__ == "__main__":
    out = Path(sys.argv[1])
    observe = partial(update, path=out / "timing.tsv", repeats=int(sys.argv[5]))
    main(out, *map(int, sys.argv[2:5]), observe=observe)
