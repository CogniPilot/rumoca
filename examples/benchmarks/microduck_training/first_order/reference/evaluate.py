# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Offline evaluation in one common simulator for both actors. Never timed as training."""

import hashlib
import json

import jax
import jax.numpy as jnp
import numpy as np
from nablapo.core import checkpoint
from nablapo.core.trainer import actor_spec_for
from nablapo.core.tree import select
from nablapo.nets import actor

import fixture
import foot_support
from walking import tracking

# One training command, two unseen forward speeds and two unseen turning commands.
COMMANDS = (fixture.COMMAND, (.15, 0., 0.), (.30, 0., 0.), (.25, 0., .5), (.25, 0., -.5))


def load(path, spec):
    """Accept the upstream checkpoint or the equivalent network + running moments in JSON."""
    template = actor.init(jax.random.PRNGKey(0), spec)
    if path.suffix == ".npz":
        state, meta = checkpoint.read(path)
        params = checkpoint.restore(state, "actor", template)
    elif path.suffix == ".json":
        data = json.loads(path.read_text(encoding="utf-8"))
        pi = data["actor"]
        if set(pi) != {"net", "obs_norm"}:
            raise ValueError("expected net and obs_norm")
        params = dict(net=[tuple(layer) for layer in pi["net"]], obs_norm=tuple(pi["obs_norm"]))
        meta = {k: data[k] for k in ("update", "seed", "worlds") if k in data}
    else:
        raise ValueError("expected a .npz or .json policy")

    def check(expected, array):
        x = np.asarray(array, dtype=np.float32)
        if x.shape != expected.shape or not np.isfinite(x).all():
            raise ValueError(f"expected finite parameter shape {expected.shape}, got {x.shape}")
        return jnp.asarray(x)

    params = jax.tree.map(check, template, params)
    if np.any(np.asarray(params["obs_norm"][1]) < 0):
        raise ValueError("negative input variance")
    return params, meta


# Independent, sign-paired initial base disturbances at the training command.
# A nonzero velocity leaves the nominal contact geometry and load state intact.
RESET_VELOCITIES = tuple(
    tuple(sign * magnitude if j == axis else 0. for j in range(6))
    for axis, magnitude in ((0, .03), (1, .03), (3, .25), (4, .25))
    for sign in (-1., 1.)
)


def trajectory(env, apply, params, commands, velocities=None):
    """Evaluate raw, noiseless policy outputs through BenchEnv.applied (tanh, then range)."""
    n = len(commands)
    env.task.command = jnp.asarray(commands, jnp.float32)
    initial = env.batch_reset(None, n)
    if velocities is not None:
        v = initial.ts.qvel.at[:, :6].set(jnp.asarray(velocities, initial.ts.qvel.dtype))
        initial = initial._replace(ts=initial.ts._replace(qvel=v))

    def body(carry, _):
        state, alive = carry
        raw = apply(params, *env.policy_obs(state))
        after = env.batch_step(state, raw)
        reward = env.reward(state, after, raw)[0]
        fallen = env.terminated(after)
        error, up = tracking(after.ts, env.task.command)
        row = dict(qpos=after.ts.qpos, qvel=after.ts.qvel, act=after.ts.aux["act"], raw=raw,
                   action=env.applied(raw), reward=reward, error=error, upright=up, live=alive, fallen=fallen)
        keep = alive & ~fallen
        # Dead lanes step from a benign state to keep the fixed batch valid. Those outputs never count.
        return (select(keep, after, initial), keep), row

    _, result = jax.lax.scan(body, (initial, jnp.ones(n, bool)), None, length=fixture.LIMIT)
    qvel, result = jax.device_get((initial.ts.qvel, result))
    if not np.isfinite(qvel).all() or not all(np.isfinite(x).all() for x in result.values()):
        raise ArithmeticError("non-finite evaluation trajectory")
    return qvel, result


def summarize(trace, lane, command, held_out, model):
    live = trace["live"][:, lane]
    count = int(live.sum())
    if count == 0 or not np.array_equal(live, np.arange(fixture.LIMIT) < count):
        raise ValueError("non-contiguous episode")
    cmd = np.asarray(command)
    # Hold the final position and assign zero speed after falling. No early-out reward or error advantage.
    error = np.where(live[:, None], trace["error"][:, lane], -cmd)
    displacement = trace["qpos"][count - 1, lane, :2]
    rms = np.sqrt(np.mean(error ** 2, axis=0))
    fell = bool(trace["fallen"][count - 1, lane])
    # Exclude the falling pose as well as every masked post-reset sample.
    support = foot_support.measure(model[0], model[1], trace["qpos"][:count - int(fell), lane])
    return dict(command=cmd, held_out=held_out, decisions=count, fell=fell, support=support,
                displacement_m=displacement, forward_speed_m_s=cmd[0] + error[:, 0].mean(),
                forward_rmse_m_s=rms[0], lateral_rmse_m_s=rms[1], yaw_rmse_rad_s=rms[2],
                mean_up_while_live=trace["upright"][:count, lane].mean(),
                integrated_reward=trace["reward"][:count, lane].sum())


def evaluate(cfg, env, path, out, model):
    spec = actor_spec_for(env, cfg, "mlp")
    params, meta = load(path, spec)
    apply = actor.make(spec)[0]
    # Keep the five existing lanes in their original batch. Batch size affects
    # kernel selection, so the reset bank uses its own independent scan.
    _, rows = trajectory(env, apply, params, COMMANDS)
    np.savez(out / "trajectory.npz", **rows)
    result = [summarize(rows, i, cmd, i != 0, model) for i, cmd in enumerate(COMMANDS)]

    commands = (fixture.COMMAND,) * len(RESET_VELOCITIES)
    qvel, resets = trajectory(env, apply, params, commands, RESET_VELOCITIES)
    np.savez(out / "reset-trajectory.npz", initial_qvel=qvel, **resets)
    probes = [dict(initial_qvel=qvel[i], result=summarize(resets, i, cmd, True, model))
              for i, cmd in enumerate(commands)]
    fixture.dump(out / "evaluation.json", dict(results=result, resets=probes, policy=meta,
                 policy_sha256=hashlib.sha256(path.read_bytes()).hexdigest()))
