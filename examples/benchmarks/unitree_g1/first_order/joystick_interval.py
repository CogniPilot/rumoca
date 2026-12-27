# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""External comparison only. Capture the pinned NablaPO physics and joystick derivatives."""

from importlib.metadata import version
from pathlib import Path
import sys

import jax
import jax.numpy as jnp
import numpy as np
from nablaengine import jax_ffi
from nablaengine.forest_engine import tape
from nablapo.physics import engine
from nablapo.config.loader import load_config
from nablapo.core.trainer import jax_setup
from nablapo.core.windows import termination_penalty
from nablapo.tasks.joystick.env import JoystickEnv, State, Xi
from nablapo.tasks.tracking.task import scene_path


def tick_outputs(model, physics, args, result, worlds):
    q, v, w, _, records = jax_ffi.forward(*args, iterations=10, substeps=4, tape=True)
    for value, expected in zip((q, v, w), result[:3], strict=True):
        if not np.array_equal(np.asarray(value).view("u4"), np.asarray(expected).view("u4")):
            raise ValueError("different final state with recording enabled")
    decoded = tape.decode(np.asarray(records).reshape(worlds, 4, -1), model,
                          physics.nconmax, physics.njmax)
    state = [np.concatenate((decoded[key][:, 1:], np.asarray(last)[:, None]), axis=1)
             for key, last in (("qpos", q), ("qvel", v))]
    stats = np.stack([decoded[key] for key in ("niter", "ncon", "nefc", "nlim")], axis=-1)
    return np.concatenate((*state, decoded["qacc"], stats), axis=-1)


TERMS = (
    "v_lin", "v_lin_fine", "v_yaw", "v_yaw_fine", "v_upright", "v_height",
    "v_pose_upper", "v_pose_leg", "v_slip", "v_clear", "v_flight", "v_impact",
    "v_gait", "v_swing_h", "v_sep", "v_arm_body", "v_arm_env", "v_arm_latcm",
    "v_arm_swing", "v_arm_elbow", "sat", "action_rate", "joint_limit",
)


def task_oracle(env, window):
    """Differentiate the pinned task directly, independently of its physics VJP."""
    def outputs(x, p):
        q, v, xp, xq, cv, sc, avg, prev, a = jnp.split(x, (36, 71, 164, 288, 474, 567, 569, 598))
        friction, bias, com, kp, delay, cmd, mult, phase, since, ramp = jnp.split(
            p, (1, 30, 33, 62, 63, 66, 69, 70, 71))
        dx = env.d0.replace(qpos=q, qvel=v, xpos=xp.reshape(-1, 3), xquat=xq.reshape(-1, 4),
                            cvel=cv.reshape(-1, 6), subtree_com=sc.reshape(-1, 3))
        xi = Xi(friction[0], bias, com, kp, delay[0], cmd, mult, phase[0], since[0],
                None, None, None, avg)
        now = State(dx, None, None, None, a, xi, None)
        before = now._replace(prev_a=prev)
        task = env.bind({"arm_ramp": ramp[0]})
        reward, terms = task.reward(before, now, a)
        if set(terms) != set(TERMS):
            raise ValueError("the active reward terms changed")
        pen = termination_penalty(task.hazard_features(now)[None], task.hazard_thresholds,
                                  window.term_penalty, window.term_penalty_offsets, task.dt)[0]
        diagnostics = jnp.stack([*(terms[t] for t in TERMS), pen, reward + pen,
                                 task.terminated(now).astype(jnp.float32)])
        return jnp.concatenate([diagnostics, task.critic_obs(now), task.ctrl_state(before, a)])

    # Keep the two scalar objectives independent. Fusing two pullbacks from a
    # shared tape changed some batched quaternion derivatives on the RTX 3090.
    primal = jax.jit(jax.vmap(outputs))
    total = jax.jit(jax.vmap(jax.grad(lambda x, p: outputs(x, p)[24])))
    seeded = jax.jit(jax.vmap(jax.grad(lambda x, p, bar: jnp.vdot(outputs(x, p), bar))))

    def push(x, p, direction):
        return jax.jvp(lambda point: outputs(point, p), (x,), (direction,))[1]

    tangent = jax.jit(jax.vmap(push))

    def evaluate(x, p, cot):
        y, reward, mixed = primal(x, p), total(x, p), seeded(x, p, cot)
        direction = np.random.default_rng(20261229).standard_normal(x.shape, dtype=np.float32)
        dy = np.asarray(tangent(x, p, direction), dtype=np.float64)
        check_pairing("reward", direction, reward, dy[:, 24:25])
        check_pairing("seeded", direction, mixed, dy * cot)
        return y, reward, mixed

    return evaluate


def check_pairing(name, direction, pullback, pushed):
    """Check <v,Jd> = <J^T v,d> in every world before accepting the oracle."""
    pulled = direction.astype(np.float64) * np.asarray(pullback)
    error = np.abs(pushed.sum(axis=1) - pulled.sum(axis=1))
    scale = 1.0 + np.abs(pushed).sum(axis=1) + np.abs(pulled).sum(axis=1)
    ratio = error / scale
    if not np.all(ratio <= 1e-5):
        raise ValueError(f"inconsistent {name} derivatives in world {ratio.argmax()}: {ratio.max()}")


def task_inputs(worlds, result, friction, com, store, oracle):
    """Reproducible probes include change/steady commands, delay, arm ramp and saturation."""
    rng = np.random.default_rng(20261228)
    def uniform(width, low, high):
        return rng.uniform(low, high, (worlds, width)).astype(np.float32)

    rows = np.arange(worlds)
    cmd = uniform(3, [-0.8, -0.5, -1.2], [1.2, 0.5, 1.2])
    cmd[rows % 5 == 1] = 0
    p = np.column_stack([friction, uniform(29, -0.01, 0.01), com, uniform(29, 0.8, 1.2),
                         rows % 2, cmd, uniform(3, [0.75, 0.6, 0.3], [1.3, 1.6, 2.0]),
                         uniform(1, 0, 1), rows % 127, (rows + 2) % 3 / 2]).astype(np.float32)
    x = np.column_stack([result[3], result[1], *(y.reshape(worlds, -1) for y in result[4:]),
                         uniform(2, -0.15, 0.15), uniform(29, -1, 1), uniform(29, -4, 4)])
    cot = uniform(225, -1, 1)
    y, reward, mixed = oracle(x, p, cot)
    for name, data in (("features", x), ("context", p), ("cot_task", cot),
                       ("task", y), ("grad_reward", reward), ("grad_task", mixed)):
        store(name, data)


def capture(model, physics, source, output, worlds, oracle):
    def load(name):
        data = np.fromfile(source / f"{name}.bin", dtype="<f4")
        return jnp.asarray(data.reshape(worlds, -1))

    def store(name, value):
        data = np.asarray(value, dtype="<f4")
        if data.shape[0] != worlds or not np.all(np.isfinite(data)):
            raise ValueError(f"invalid reference output {name}")
        data.tofile(output / f"{name}.bin")

    output.mkdir()
    args = (load("q"), load("v"), load("w"), load("u"), load("friction")[:, 0], load("com"))
    jax_ffi.read_diagnostics()
    result, pullback = jax.vjp(physics.step, *args)
    names = ("next_q", "next_v", "next_w", "qn", "xp", "xq", "cv", "sc")
    for name, value in zip(names, result, strict=True):
        store(name, value)
    # First isolate dynamics. All kinematic return values have zero cotangents.
    cot = (load("cot_q"), load("cot_v"), *jax.tree.map(jnp.zeros_like, result[2:]))
    dq, dv, _, du, _, _ = pullback(cot)
    for name, value in zip(("grad_q", "grad_v", "grad_u"), (dq, dv, du), strict=True):
        store(name, value)
    counts = jax_ffi.read_diagnostics()
    # Independently excite every channel, including the world and subtree
    # centers, as well as the direct position and velocity return values.
    rng = np.random.Generator(np.random.PCG64(20261227))
    bars = tuple(jnp.asarray(rng.standard_normal(y.shape, dtype=np.float32)) for y in result[3:])
    for name, value in zip(names[3:], bars, strict=True):
        store(f"cot_{name}", value)
    dq, dv, _, du, _, _ = pullback((*cot[:3], *bars))
    for name, value in zip(("full_q", "full_v", "full_u"), (dq, dv, du), strict=True):
        store(name, value)
    counts.update({f"full.{k}": v for k, v in jax_ffi.read_diagnostics().items()})
    kq, kv = jax_ffi.kinematics_backward(*result[:2], args[5], *bars)
    store("kin_q", kq + cot[0])
    store("kin_v", kv + cot[1])
    store("ticks", tick_outputs(model, physics, args, result, worlds))
    task_inputs(worlds, result, args[4], args[5], store, oracle)
    return counts


def main(inputs, output, worlds, cases):
    jax_setup()
    config = load_config(Path("configs/demos/joystick_early.toml"))
    cfg = config.task
    env = JoystickEnv(cfg, scene_path())
    physics = engine.make(env.m, [worlds], env.foot_pairs, env.torso_id,
                          normal=cfg.engine_normal, clamp_kv=cfg.engine_clamp_kv, engine=cfg.engine)[worlds]
    meta = {k: str(v) for k, v in physics.options.items()}
    meta.update({k: str(v) for k, v in engine.info(physics).items() if v is not None})
    for package in ("jax", "mujoco", "nablaengine"):
        meta[f"packages.{package}"] = version(package)
    oracle = task_oracle(env, config.learner.window)
    meta["task.matmul"] = str(jax.config.jax_default_matmul_precision)
    meta["task.recipe"] = "demos/joystick_early"
    meta["task.terms"] = ",".join(TERMS)
    meta["task.height"] = str(env.z_stand)
    meta["task.ankle_height"] = str(env.foot_z0)
    for case in cases:
        counts = capture(env.m, physics, inputs / case, output / case, worlds, oracle)
        meta.update({f"{case}.{k}": str(v) for k, v in counts.items()})
    with (output / "forest.tsv").open("x", encoding="utf-8") as f:
        print("key", "value", sep="\t", file=f)
        for key in sorted(meta):
            print(key, meta[key], sep="\t", file=f)


if __name__ == "__main__":
    main(Path(sys.argv[1]), Path(sys.argv[2]), int(sys.argv[3]), sys.argv[4:])
