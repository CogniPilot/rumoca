# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Independent control probes for the stock G1 and retargeted A3. No policy or training."""

from hashlib import sha256
import json
import os
from pathlib import Path
import sys
import tomllib

import numpy as np


def states(env):
    q = np.repeat(np.asarray(env.ref_qpos)[:-1], 4, axis=0)
    v = np.repeat(np.asarray(env.ref_qvel)[:-1], 4, axis=0)
    if q.shape != (2624, 43) or v.shape != (2624, 41):
        raise ValueError("unexpected control probe dimensions")
    return q, v


def perturbed(env, *, with_action=False):
    """Four control and velocity noise levels for every nonterminal clip frame."""
    q, v = states(env)
    u = np.repeat(np.asarray(env.ref_qpos)[1:, 7:36], 4, axis=0)
    scale = np.tile(np.array([0, .01, .05, .25], dtype="<f4"), 656).reshape(-1, 1)
    rng = np.random.default_rng(966007)
    action = scale * rng.standard_normal(u.shape).astype("<f4")
    u += action * np.asarray(env.action_scale)
    u = np.clip(u, np.asarray(env.ctrl_lo), np.asarray(env.ctrl_hi))
    v += .05 * scale * rng.standard_normal(v.shape).astype("<f4")
    inputs = (q, v, np.zeros_like(v), u)
    return (inputs, action) if with_action else inputs


def bounds(env):
    """At and one FP32 value outside each limit. Keep torque well inside saturation."""
    q, v = states(env)
    lo, hi = np.asarray(env.ctrl_lo), np.asarray(env.ctrl_hi)
    u = np.clip(q[:, 7:36], lo, hi)
    rows = np.arange(len(q))
    joint = (rows // 4) % 29
    limit = np.where(rows % 4 < 2, lo[joint], hi[joint])
    outside = np.nextafter(limit, np.where(rows % 4 < 2, -np.inf, np.inf).astype("<f4"))
    q[rows, joint + 7] = limit
    v[rows, joint + 6] = 0
    u[rows, joint] = np.where(rows % 2 == 0, limit, outside)
    return q, v, np.zeros_like(v), u


def check_bounds(step, ticks, ordered):
    """Prove that the clipping branch is exercised independently of force limits."""
    if step.shape != (2624, 238 + ticks * 4) or not np.isfinite(step).all():
        raise ValueError("invalid step layout")
    rows = np.arange(len(step))
    joint = (rows // 4) % 29
    du = step[rows, joint - 29]
    if np.any(du[1::2] != 0):
        raise ValueError("control outside the range has a derivative")
    if np.any(du[0::2] == 0):
        raise ValueError("unchanged control endpoint lost its derivative")
    # The default contact path may produce a different ordering. Require
    # state bit equality for the sorted path and report it for both.
    bits = step[:, :125].view("<u4")
    changed = int(np.any(bits[0::2] != bits[1::2], axis=1).sum())
    if ordered and changed:
        raise ValueError("unchanged controls and saturated controls disagree in forward motion")
    return {"pairs": len(step) // 2, "state_changes": changed}


def compare_orders(original, other):
    first = tomllib.loads((original / "capture.toml").read_text())
    if first["order"] != "default" or other["order"] != "ordered" or first["key"] == other["key"]:
        raise ValueError("expected two different reference deployments")
    for key in ("input", "pairs", "control_sha256", "protocol"):
        if first[key] != other[key]:
            raise ValueError(f"probe input mismatch in {key}")


def capture(folder, order, cfg, info):
    """Record exactly the forward and reverse calls used in the actor harness."""
    from nablapo.core.trainer import jax_setup
    from nablapo.tasks.hoi.task import HoiTask

    sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
    from interval import write_reference

    if order not in ("ordered", "default"):
        raise ValueError("unknown contact order")
    ordered = order == "ordered"
    root = Path(folder)
    if not ordered:
        root.mkdir()
    jax_setup()
    env = HoiTask(cfg).make_env()
    env.attach_physics()
    if env._sur:
        raise ValueError("surrogate derivatives were enabled")
    cases = [
        (perturbed, "controlled commands 4 per motion frame, actor not invoked"),
        (bounds, "each joint at lower and upper range and one FP32 value outside; actor not invoked"),
    ]
    for make, description in cases:
        original = root / make.__name__
        dest = original / "ordered" if ordered else original
        protocol = {"protocol_sha256": sha256(description.encode()).hexdigest()}
        record = write_reference(env.m, cfg, make(env), dest, protocol, order, synthetic=True)
        if ordered:
            compare_orders(original, record)
        evidence = {**info, "probe": description, "generator_sha256": sha256(Path(__file__).read_bytes()).hexdigest()}
        if make is bounds:
            for t in (1, 4):
                step = np.fromfile(dest / f"step{t}.bin", "<f4").reshape(2624, -1)
                evidence[f"step{t}"] = check_bounds(step, t, ordered)
        (dest / "probe.json").write_text(json.dumps(evidence, sort_keys=True, indent=2) + "\n")


def g1_source(cfg, task):
    """Recreate the stock scene and verify its motion before consuming any native data."""
    from nablapo.tasks.g1 import model
    from nablapo.tasks.hoi.scene import build_scene
    from nablapo.tasks.hoi.task import HoiTask, scene_path

    scene = build_scene(scene_path(), cfg)
    lib = HoiTask(cfg).library()
    clip, = cfg.clips
    source = Path(os.environ["OMNIRETARGET_DIR"]) / f"{clip}.npz"
    motion = np.column_stack((lib.qpos, lib.qvel)).astype("<f4").tobytes()
    if motion != (task / "motion.f32").read_bytes():
        raise ValueError("stock and native G1 motions differ")
    return scene, {
        "model": model.MODEL_ID,
        "source_clip_sha256": sha256(source.read_bytes()).hexdigest(),
        "motion_sha256": sha256(motion).hexdigest(),
        "scene_sha256": sha256(scene.xml.encode()).hexdigest(),
    }


if __name__ == "__main__":
    from nablapo.config import resolve

    config = resolve("nablapo:demos/hoi_box.toml").config.task
    _, identity = g1_source(config, Path(sys.argv[1]))
    capture(sys.argv[2], sys.argv[3], config, identity)
