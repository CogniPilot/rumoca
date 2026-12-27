# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""External comparison only. Capture the unmodified NablaPO physics VJP."""

from importlib.metadata import version
from pathlib import Path
import sys

import jax
import jax.numpy as jnp
import numpy as np
from nablaengine import jax_ffi
from nablaengine.forest_engine import tape
from nablapo.physics import engine
from nablapo.tasks.joystick.config import JoystickConfig
from nablapo.tasks.joystick.env import JoystickEnv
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


def capture(model, physics, source, output, worlds):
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
    return counts


def main(inputs, output, worlds, cases):
    cfg = JoystickConfig()
    env = JoystickEnv(cfg, scene_path())
    physics = engine.make(env.m, [worlds], env.foot_pairs, env.torso_id,
                          normal=cfg.engine_normal, clamp_kv=cfg.engine_clamp_kv, engine=cfg.engine)[worlds]
    meta = {k: str(v) for k, v in physics.options.items()}
    meta.update({k: str(v) for k, v in engine.info(physics).items() if v is not None})
    for package in ("jax", "mujoco", "nablaengine"):
        meta[f"packages.{package}"] = version(package)
    for case in cases:
        counts = capture(env.m, physics, inputs / case, output / case, worlds)
        meta.update({f"{case}.{k}": str(v) for k, v in counts.items()})
    with (output / "forest.tsv").open("x", encoding="utf-8") as f:
        print("key", "value", sep="\t", file=f)
        for key in sorted(meta):
            print(key, meta[key], sep="\t", file=f)


if __name__ == "__main__":
    main(Path(sys.argv[1]), Path(sys.argv[2]), int(sys.argv[3]), sys.argv[4:])
