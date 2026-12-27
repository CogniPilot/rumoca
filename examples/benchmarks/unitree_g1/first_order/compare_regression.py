# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Time the original NablaPO regression equations on recorded G1 minibatches."""

from pathlib import Path
import sys
import time

import jax
import jax.numpy as jnp
from jax.extend import core
import numpy as np
from nablapo.core import config, schedules, targets, trainer
from nablapo.nets import actor
from nablapo.tasks.joystick.env import Mirror


def read(path, dtype="<f4"):
    return jnp.asarray(np.fromfile(path, dtype=dtype))


def policy(fit):
    weights = read(fit / "before.f32")
    params, offset = {}, 0
    for name in ("enc", "dec"):
        widths = np.fromfile(fit / f"{name}.u32", dtype="<u4").tolist()
        params[name] = []
        for a, b in zip(widths, widths[1:]):
            end = offset + a * b
            w = weights[offset:end].reshape(a, b)
            params[name].append((w, weights[end:end + b]))
            offset = end + b
    if offset != weights.size:
        raise ValueError("wrong parameter count")
    spec = actor.ActorSpec("enc_dec", 930, 8, 29, hidden=tuple(widths[1:-1]), precision="bf16x")
    return actor.make(spec)[0], params


def inputs(root):
    fit, rows = root / "fit", root / "targets"
    model, params = policy(fit)
    rates = read(fit / "rates.f32")
    batch = (fit / "ids.i32").stat().st_size // (4 * rates.size)
    cfg = config.TargetConfig(batch=batch, steps=rates.size, mirror_loss=0.1)
    schedule = config.ScheduleConfig(warmup_steps=100, decay_steps=16000, decay_to=1.0)
    lr = schedules.policy_schedule(schedule, 0.0006, cfg.steps)
    np.testing.assert_allclose(jax.vmap(lr)(jnp.arange(cfg.steps)), rates, atol=1e-10)
    optim = config.OptimConfig(b1=0.9, b2=0.95, elem_clip=0.1, global_clip=1.0)
    tx = trainer.actor_optimizer(optim, lr)
    symw = read(fit / "symmetry.f32").reshape(64, -1)
    n = symw.shape[1]
    buf = targets.init_buffer(cfg, 64, n, 930, 8, 29, tx.init(params))
    scale = read(rows / "scale.f32")
    perm = read(fit / "action_map.i32", "<i4")
    mirror = Mirror(jnp.abs(perm) - 1, jnp.sign(perm).astype(jnp.float32), 29)
    apply = targets.make_update(cfg, 64, n, 3.0, 16000, scale, model, tx, 0, mirror, 1, lr, None)
    grad = read(rows / "loss_gradient.f32").reshape(64, n, 29)
    key = read(fit / "key.i32", "<u4")
    hist = read(fit / "hist.bf16", "<u2").view(jnp.bfloat16).reshape(64, n, 930)
    goal = read(fit / "goal.bf16", "<u2").view(jnp.bfloat16).reshape(64, n, 8)
    outs = dict(a_pi=read(rows / "action.f32").reshape(64, n, 29), hist=hist, goal=goal, symw=symw)
    return apply, (params, buf, grad, outs, key)


def isolate(update, args, root):
    # Cut the pinned JAX program at the upstream training scan. Replace
    # only its random index draws with the captured window/time/world IDs.
    whole = jax.make_jaxpr(update)(*args)
    (pos, loop), = [(i, eq) for i, eq in enumerate(whole.eqns) if eq.primitive.name == "scan"]
    body = loop.params["jaxpr"]
    ncarry = len(body.outvars) - 1
    nconst = len(body.invars) - ncarry - 1
    draws = [(i, eq.outvars[0]) for i, eq in enumerate(body.eqns) if eq.params.get("name") == "_randint"]
    if nconst <= 0 or loop.params["unroll"] != 1 or loop.params["reverse"]:
        raise ValueError("unexpected scan signature")
    if [i for i, _ in draws] != [5, 7, 9] or body.consts:
        raise ValueError("unexpected JAX random prefix")
    prefix = whole.replace(eqns=whole.eqns[:pos], outvars=loop.invars)
    values = jax.jit(core.jaxpr_as_fun(prefix))(*jax.tree.leaves(args))
    incoming = list(body.invars[:-1]) + [v for _, v in draws]
    reg = core.jaxpr_as_fun(body.replace(eqns=body.eqns[10:], invars=incoming))
    shape = (loop.params["length"], -1)
    ids = read(root / "fit" / "ids.i32", "<i4").reshape(shape)
    worlds = args[2].shape[1]
    indices = (jnp.zeros_like(ids), ids // worlds, ids % worlds)

    def fit(constants, state, indices):
        def step(carry, idx):
            result = reg(*constants, *carry, *idx)
            return result[:-1], result[-1]

        state, losses = jax.lax.scan(step, state, indices)
        return state, jnp.mean(losses)

    constants = list(values[:nconst])
    i, = [i for i, x in enumerate(constants) if x.shape == (1, 64, worlds, 29)]
    saved = read(root / "targets" / "target.f32").reshape(constants[i].shape)
    np.testing.assert_allclose(constants[i], saved, atol=2e-6, rtol=2e-6)
    constants[i] = saved
    return fit, (constants, values[nconst:-1], indices)


def measure(fn, args):
    executable = jax.jit(fn).lower(*args).compile()
    jax.block_until_ready(args)
    for _ in range(3):
        jax.block_until_ready(executable(*args))
    times = []
    for _ in range(25):
        start = time.perf_counter_ns()
        result = jax.block_until_ready(executable(*args))
        times.append(time.perf_counter_ns() - start)
    return result, times


def run(root, out):
    if jax.default_backend() != "gpu":
        raise ValueError("a CUDA reference is required")
    update, args = inputs(root)
    fit, replay = isolate(update, args, root)
    p, buf, loss, _ = jax.block_until_ready(jax.jit(update)(*args))
    (check, actual), times = measure(fit, replay)
    reference = jax.tree.leaves((p, buf["opt"]))
    # A changed reduction tree can round the final FP32 mean differently.
    # Keep the state check bitwise and report any change to the mean.
    np.testing.assert_array_max_ulp(loss, actual, maxulp=1)
    print(f"Mean loss upstream {float(loss):.10g}, isolated {float(actual):.10g}")
    for a, b in zip(check, reference, strict=True):
        if not np.isfinite(np.asarray(a)).all() or not np.array_equal(a, b):
            raise ValueError("isolated regression changed upstream parameters or optimizer state")
    print(f"Identical {len(reference)} parameter and optimizer arrays in both upstream runs")
    out.mkdir()
    with (out / "wall.tsv").open("x") as table:
        print("repeat\telapsed_ns", file=table)
        for i, ns in enumerate(times):
            print(f"{i}\t{ns}", file=table)


if __name__ == "__main__":
    run(Path(sys.argv[1]), Path(sys.argv[2]))
