# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Audit EMA position setpoints on fresh, noise-free carry resets.

Use the pinned NablaPO Python, MENAGERIE_DIR, OMNIRETARGET_DIR and PYTHONPATH.
The study must retain its modules and both raw checkpoints. No physics ticks
or optimizer steps run. A clipped command need not imply saturated torque.
"""

import argparse
from contextlib import nullcontext
from dataclasses import asdict, replace
import json
import os
from pathlib import Path
import sys

os.environ.update(CUDA_VISIBLE_DEVICES="", JAX_PLATFORMS="cpu")
sys.dont_write_bytecode = True

import jax
import jax.numpy as jnp
import numpy as np
from nablapo.config import resolve
from nablapo.core import checkpoint
from nablapo.core.trainer import actor_spec_for
from nablapo.nets import actor as policy
from nablapo.tasks.hoi.task import HoiTask

import agibot
from agibot import digest


def arguments():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("study", type=Path, help="robot-study directory with modules/ and raw/")
    parser.add_argument("robot", choices=("agibot", "g1"))
    parser.add_argument("--seed", type=int, default=0)
    parser.add_argument("--update", type=int, default=600)
    parser.add_argument("--worlds", type=int, help="select a width if the study has several")
    args = parser.parse_args()
    if args.seed < 0 or args.update < 0 or (args.worlds is not None and args.worlds < 1):
        parser.error("expected a positive width and nonnegative seed and update")
    return args


def paths(args):
    root = args.study / "raw"

    def match(pattern):
        files = list(root.glob(pattern))
        if len(files) != 1:
            raise ValueError(f"expected one {root / pattern}, got {len(files)}. Check --worlds, --seed and --update")
        return files[0]

    base = f"{args.robot}-nablapo-{args.worlds or '*'}-"
    suffix = f"-seed{args.seed}/run-*/"
    rumoca = match(base + "rumoca" + suffix + f"training/ema-{args.update:04}.f32")
    nabla = match(base + "nabla" + suffix + f"seed-{args.seed}/ckpt/actor_{args.update:06}.npz")
    width = int(rumoca.relative_to(root).parts[0].split("-")[2])
    if width != int(nabla.relative_to(root).parts[0].split("-")[2]):
        raise ValueError("different training widths")
    return rumoca, nabla, width


def verify_files(directory, names):
    manifest = json.loads((directory / "modules.json").read_text())
    for name in names:
        if digest(directory / name) != manifest[name]:
            raise ValueError(f"changed {directory / name}")


def valid_frames(task, robot):
    mask = np.fromfile(task / "valid.u8", "u1")
    count = {"agibot": 627, "g1": 545}[robot]
    if mask.shape != (657,) or (mask > 1).any() or mask[-2:].any() or mask.sum() != count:
        raise ValueError("unexpected contact-start mask")
    return np.flatnonzero(mask).astype(np.int32)


def environment(args):
    modules = args.study / "modules"
    task = modules / args.robot / "task"
    run = modules / (args.robot + "-evaluator")
    verify_files(task.parent, ["task/valid.u8", "task/motion.f32"])
    verify_files(run, ["config.resolved.toml", "policy_spec.json"])
    frames = valid_frames(task, args.robot)
    saved = json.loads((run / "policy_spec.json").read_text())
    cfg = resolve(run.resolve() / "config.resolved.toml").config
    adapter = nullcontext()
    if args.robot == "agibot":
        verify_files(run, ["agibot.json"])
        verify_files(task.parent, ["task/A3CarryPlant.mo", "task/qpos.bin"])
        meta = json.loads((run / "agibot.json").read_text())
        adapter = agibot.bindings(task, meta["model"], cfg.task, meta.copy())
    with adapter:
        family = HoiTask(cfg.task)
        env = family.make_env(eval_mode=True)
        actual = family.policy_spec(env)
    if any(actual[k] != saved[k] for k in ("robot", "control", "task")) or not cfg.task.residual_action:
        raise ValueError("policy and carry task differ")
    motion = np.fromfile(task / "motion.f32", "<f4").reshape(657, 84)
    np.testing.assert_array_equal(motion, np.column_stack((env.ref_qpos, env.ref_qvel)))
    spec = actor_spec_for(env, cfg)
    if json.loads(json.dumps(asdict(spec))) != saved["network"]:
        raise ValueError("network layout differs from the archive")
    return env, frames, replace(spec, precision="fp32")


def observations(env, frames, spec):
    keys = jax.random.split(jax.random.PRNGKey(0), len(frames))
    reset = jax.vmap(lambda key, frame: env.reset_with(key, frame, False, False))
    state = jax.jit(reset)(keys, jnp.asarray(frames))
    np.testing.assert_array_equal(state.qpos, env.ref_qpos[frames])
    np.testing.assert_array_equal(state.qvel, env.ref_qvel[frames])
    history, goal = env._obs(state)
    if history.shape != (len(frames), spec.hist_dim) or goal.shape != (len(frames), spec.goal_dim):
        raise ValueError("unexpected actor input shape")
    return history, goal


def actors(rumoca, nabla, spec, update):
    from score_native import read_actor

    native = read_actor(rumoca, spec)
    arrays, meta = checkpoint.read(nabla)
    if meta["actor"] != "ema" or meta["update"] != update:
        raise ValueError("expected a matching EMA checkpoint")
    reference = checkpoint.restore(arrays, "actor", native)
    return {"rumoca": native, "nabla": reference}


def measure(env, frames, action):
    if action.shape != (len(frames), 29) or not np.isfinite(action).all():
        raise ValueError("invalid policy actions")
    base = env.ref_qpos[frames + 1, 7:36]
    request = base + env.action_scale * action
    limited = jax.vmap(env.ctrl_of)(action, jnp.asarray(frames))
    np.testing.assert_array_equal(limited, jnp.clip(request, env.ctrl_lo, env.ctrl_hi))
    clipped = np.asarray((request < env.ctrl_lo) | (request > env.ctrl_hi))
    names = [env.m.joint(int(j)).name for j in env.m.actuator_trnid[:, 0]]
    return {
        "frames_with_clipping": int(clipped.any(axis=1).sum()),
        "frames_over_0_01_rad": int(np.any(np.abs(request - limited) > .01, axis=1).sum()),
        "max_clip_rad": float(np.abs(request - limited).max()),
        "frames_by_joint": dict(zip(names, clipped.sum(axis=0).tolist(), strict=True)),
    }


def main():
    args = arguments()
    sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
    rumoca, nabla, width = paths(args)
    env, frames, spec = environment(args)
    history, goal = observations(env, frames, spec)
    models = actors(rumoca, nabla, spec, args.update)
    apply = jax.jit(policy.make(spec)[0])
    result = {
        "protocol": "independent valid reset frames, FP32, noise off, one inference, no rollout",
        "robot": args.robot, "valid_frames": len(frames), "update": args.update,
        "seed": args.seed, "worlds": width,
        "checkpoints": {"rumoca": digest(rumoca), "nabla": digest(nabla)},
    }
    for key, weights in models.items():
        result[key] = measure(env, frames, apply(weights, history, goal))
    print(json.dumps(result, indent=2))


if __name__ == "__main__":
    main()
