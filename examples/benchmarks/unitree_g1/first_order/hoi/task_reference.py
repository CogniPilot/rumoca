# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""External comparison only. Evaluate the pinned NablaPO task on ordered steps."""

import os
import sys
import tomllib
from hashlib import sha256
from pathlib import Path
from unittest.mock import patch

import jax
import jax.numpy as jnp
import numpy as np
from nablapo.core.windows import termination_penalty
from nablapo.eval.runner import RunEvaluator
from nablapo.tasks.hoi import geometry

from capture import TERMS


def distance_reference(env, obj, q, v, seed):
    """Re-evaluate the distance contribution at the same inputs in binary64."""
    jax.config.update("jax_enable_x64", True)
    rates = jnp.asarray(v, dtype=jnp.float64)

    def gaps(pose):
        d, _ = env._distances(env.K.fk(env.o, pose, rates), obj)
        if d.dtype != jnp.float64:
            raise ValueError("distance reference lost precision")
        return jnp.clip(d, -0.05, 0.3)

    @jax.jit
    def evaluate(pose, weights):
        _, back = jax.vjp(gaps, pose)
        return back(weights)[0]

    pose = jnp.asarray(q, dtype=jnp.float64)
    weights = jnp.asarray(seed[:, 894:905], dtype=jnp.float64)
    adjoint = evaluate(pose, weights)
    step = 1e-6
    dz = jnp.zeros_like(pose).at[:, 2].set(step)
    forward = jax.jit(gaps)
    numerical = jnp.sum(weights * (forward(pose + dz) - forward(pose - dz)), axis=1) / (2 * step)
    peak = float(jnp.max(jnp.abs(numerical - adjoint[:, 2])))
    print(f"Distance VJP vs centered pelvis height perturbations, peak {peak:.6g}")
    if not np.isfinite(peak) or peak > 1e-5:
        raise ValueError("check for a contact or clip boundary in the reference sample")
    return adjoint


def record(run, directory):
    e = RunEvaluator(str(run), "hoi_box_nominal").ev.env
    if not np.array_equal(np.asarray(e.w_pair), [1] * 9 + [0, 0]):
        raise ValueError("unexpected G1 contact weights")
    record_task(e, directory)


def record_task(e, directory, raw_actions=None):
    """Reuse the task and VJP checks on held actor commands or raw control probes."""
    metadata = tomllib.loads((directory / "capture.toml").read_text())
    if metadata["order"] != "ordered" or os.environ.get("DK_DEFER_BOX") != "1":
        raise ValueError("expected sorted box contacts")
    digests = {"input": metadata["input"]}
    n = 4 * 656

    def save(name, *parts):
        a = np.concatenate([np.asarray(p).reshape(n, -1) for p in parts], axis=1).astype("<f4")
        if not np.isfinite(a).all():
            raise ValueError(f"nonfinite {name}")
        a.tofile(directory / f"{name}.f32")
        digests[name] = sha256(a.tobytes()).hexdigest()

    if e.n_frames != 657 or (raw_actions is None) != ("actor" in metadata):
        raise ValueError("unexpected clip or command source")
    data = (directory / "input.bin").read_bytes()
    if sha256(data).hexdigest() != digests["input"]:
        raise ValueError("ordered state input changed")
    q, v, warm, u, _ = jnp.split(jnp.asarray(np.frombuffer(data, "<f4").reshape(n, 238)),
                                  [43, 84, 125, 154], axis=1)
    f = jnp.arange(n) // 4
    q2, v2, w2, contacts = e.step_fn(q, v, warm, u, jnp.ones(n), jnp.zeros((n, e.cw)))
    step = np.fromfile(directory / "step4.bin", "<f4").reshape(n, 254)
    if not np.array_equal(np.asarray(jnp.concatenate([q2, v2, w2], 1)), step[:, :125]):
        raise ValueError("reference task and physics replay disagree")
    force, touch = e.contact_outputs(contacts)
    save("force", force, touch)
    # The actor capture only has held targets. The synthetic probes retain
    # raw residuals to exercise the command clip and its pullback.
    if raw_actions is None:
        action = (u - e.ref_qpos[f + 1, 7:36]) / e.action_scale
        applied_history = action
    else:
        action = jnp.asarray(raw_actions)
        held = jax.vmap(e.ctrl_of)(action, f)
        np.testing.assert_array_equal(np.asarray(held), np.asarray(u))
        applied_history = jax.vmap(e.applied_action)(action, f)
        raw = e.ref_qpos[f + 1, 7:36] + e.action_scale * action
        print("Saturated command probes", np.count_nonzero(np.asarray(raw) != np.asarray(u)))
    previous = jnp.concatenate([jnp.zeros_like(action[:4]), applied_history[:-4]])
    initial = jax.jit(jax.vmap(e.reset))(jax.random.split(jax.random.PRNGKey(0), n), f)
    x = jnp.concatenate([q2, v2, previous, action], 1)
    save("data", x)

    def outputs(raw):
        q, v, prev, a = jnp.split(raw, [43, 84, 113], axis=1)
        before = initial._replace(prev_a=prev)
        applied = jax.vmap(e.applied_action)(a, f)
        # Return the exact closest segment coordinates selected by the pinned
        # implementation alongside the original function, without altering AD.
        frozen = []

        def observe(t):
            frozen.append(jax.lax.stop_gradient(t))
            return frozen[-1]

        with patch.object(geometry, "sg", observe):
            state = e._finish(before, f + 1, applied, q, v, w2, force, touch)
        if len(frozen) != 4 or frozen[-1].shape != (n, 11):
            raise ValueError("reference closest-point search changed")
        reward, terms = e._reward(before, state, a)
        penalty = termination_penalty(e._hazard(state), e.hazard_thresholds, 2., (.08, .1), .02)
        summary = jnp.stack([terms[k] for k in TERMS] + [
            penalty, reward + penalty, e._terminated(state).astype(jnp.float32)], -1)
        hist, goal = e._obs(state)
        obs = jnp.concatenate([hist[:, 9*93:10*93], goal, hist[:, 10*93:], e._cobs(state)[:, -12:]], -1)
        return (reward + penalty, obs), (summary, frozen[-1])

    @jax.jit
    def pullbacks(x, seed):
        (r, obs), back, (summary, markers) = jax.vjp(outputs, x, has_aux=True)
        # Isolate the closest-point search from all the other observations.
        no_gaps = seed.at[:, 894:905].set(0.)
        return (markers, summary, obs, back((jnp.ones_like(r), jnp.zeros_like(obs)))[0],
                back((jnp.zeros_like(r), seed))[0], back((jnp.zeros_like(r), no_gaps))[0])

    seed = np.random.default_rng(134).normal(0, .1, (n, 918)).astype("<f4")
    save("seed", seed)
    for key, value in zip(("markers", "values", "obs", "dr", "ds", "smooth"), pullbacks(x, jnp.asarray(seed)), strict=True):
        save(key, value)
    save("gap64", distance_reference(e, initial.obj, q2, v2, seed))
    with (directory / "task.toml").open("w", encoding="utf-8") as out:
        for name, digest in digests.items():
            print(f'{name} = "{digest}"', file=out)


if __name__ == "__main__":
    record(Path(sys.argv[1]), Path(sys.argv[2]))
