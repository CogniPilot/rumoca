# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Binary witnesses from the original NablaPO action fit, outside timed runs."""

from functools import wraps
from pathlib import Path

import jax
import jax.numpy as jnp
import numpy as np
import optax


def adam(state):
    def is_adam(value):
        return isinstance(value, optax.ScaleByAdamState)

    states = [s for s in jax.tree.leaves(state, is_leaf=is_adam) if is_adam(s)]
    if len(states) != 1:
        raise ValueError("expected one actor Adam state")
    return states[0]


def save_tree(path, tree):
    with path.open("xb") as stream:
        for side in ("enc", "dec"):
            for weight, bias in tree[side]:
                for values in (weight, bias):
                    if values.dtype != np.float32:
                        raise TypeError("expected FP32 actor parameters")
                    np.asarray(values, dtype="<f4", order="C").tofile(stream)


def record_optimizer(directory, opt):
    @wraps(opt.update)
    def step(grads, state, params=None, **kwargs):
        def first():
            jax.debug.callback(lambda g: save_tree(directory / "gradient.f32", g), grads, ordered=True)

        jax.lax.cond(adam(state).count == 0, first, lambda: None)
        return opt.update(grads, state, params, **kwargs)

    return opt._replace(update=step)


def sample_ids(cfg, horizon, n, key):
    return draw_ids(cfg, horizon, n, jax.random.split(key, cfg.steps))


def draw_ids(cfg, horizon, n, keys):
    # Recover the upstream sample order from the actual regression subkeys.
    # Only the reference uses JAX random. Device replay takes these row IDs.
    def one(step_key):
        _, time_key, env_key = jax.random.split(step_key, 3)
        shape = (cfg.batch,)
        return (jax.random.randint(time_key, shape, 0, horizon) * n
                + jax.random.randint(env_key, shape, 0, n))

    return jax.vmap(one)(keys)


def record_fit(root, factory, cfg, horizon, n, cot_clip, decay_steps, action_scale, actor_apply,
               opt, decay_start, mirror, n_groups, lr_fn, limits):
    directory = Path(root) / "fit"
    directory.mkdir(exist_ok=True)
    if cfg.windows != 1 or not cfg.mirror_loss or n_groups != 1 or cfg.steps_early:
        raise ValueError("expected the single-window mirror regression task")
    update = factory(cfg, horizon, n, cot_clip, decay_steps, action_scale, actor_apply,
                     record_optimizer(directory, opt), decay_start, mirror, n_groups, lr_fn, limits)

    def save(arrays, trees):
        for name in ("enc", "dec"):
            layers = trees["before"][name]
            widths = [layers[0][0].shape[0]] + [bias.size for _, bias in layers]
            np.asarray(widths, dtype="<u4").tofile(directory / f"{name}.u32")
        for name, value in trees.items():
            save_tree(directory / f"{name}.f32", value)
        for name, value in arrays.items():
            kind = {np.dtype("float32"): "f32", np.dtype("int32"): "i32",
                    np.dtype("uint16"): "bf16"}[value.dtype]
            raw = np.asarray(value, order="C")
            raw.astype(raw.dtype.newbyteorder("<"), copy=False).tofile(directory / f"{name}.{kind}")

    @wraps(update)
    def regression(actor, buf, grad_a, outs, key, steps=None):
        result = update(actor, buf, grad_a, outs, key, steps)

        def first():
            fitted, buffer, loss, _ = result
            state = adam(buffer["opt"])
            trees = dict(before=actor, after=fitted, mu=state.mu, nu=state.nu)
            arrays = dict(loss=loss, ids=sample_ids(cfg, horizon, n, key),
                          key=jax.random.key_data(key).view(jnp.int32),
                          rates=jax.vmap(lr_fn)(jnp.arange(cfg.steps)),
                          symmetry=buffer["symw"][0],
                          hist=buffer["hist"][0].view(jnp.uint16),
                          goal=buffer["goal"][0].view(jnp.uint16))
            # Feed one-based feature indices through the upstream reflection.
            for name, transform, length in (
                    ("history_map", mirror.hist, outs["hist"].shape[-1]),
                    ("goal_map", mirror.goal, outs["goal"].shape[-1]),
                    ("action_map", mirror.action, outs["a_pi"].shape[-1])):
                arrays[name] = transform(jnp.arange(1, length + 1, dtype=jnp.float32)).astype(jnp.int32)
            jax.debug.callback(save, arrays, trees, ordered=True)

        jax.lax.cond(buf["count"] == 0, first, lambda: None)
        return result

    return regression
