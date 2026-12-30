# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""External AgiBot A3 adaptation of NablaPO's Unitree G1 HOI example.

Run in a separate process in the pinned NablaPO checkout. Only the scene,
nominal pose, robot identity and reference motion are substituted. The
external environment constructs its own reference features, checks contact
starts with its own physics and performs all training and evaluation.
"""

from contextlib import contextmanager
import hashlib
import json
import os
from pathlib import Path
import sys

import numpy as np
from nablapo.cli.train import main as train
from nablapo.config import resolve
from nablapo.tasks.g1 import model as g1
from nablapo.tasks.hoi import motion, scene
from nablapo.tasks.hoi.env import HoiEnv
from nablapo.tasks.hoi.task import HoiTask

import agibot_scene


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def load_motion(folder, cfg, source_sha):
    name, = cfg.clips
    clip = Path(os.environ["OMNIRETARGET_DIR"]) / f"{name}.npz"
    if digest(clip) != source_sha:
        raise ValueError("OmniRetarget source changed")
    with np.load(clip) as data:
        fps = float(data["fps"])
        shape = data["qpos"].shape
    if shape != (395, 43) or fps != 30.0:
        raise ValueError("unexpected pose source")
    path = folder / "qpos.bin"
    raw = np.fromfile(path, "<f8").reshape(shape)
    qpos, qvel = (x.astype("<f4") for x in motion.process_clip(raw, fps, g1.DT))
    frames = len(qpos)
    if frames != 657 or not (np.isfinite(qpos).all() and np.isfinite(qvel).all()):
        raise ValueError("invalid retargeted trajectory")
    generated = np.concatenate([qpos, qvel], axis=1)
    np.testing.assert_array_equal(generated, np.fromfile(folder / "motion.f32", "<f4").reshape(frames, 84))
    return motion.HoiLibrary(qpos=qpos, qvel=qvel, last=np.full(frames, frames - 1),
                             names=[name], starts=np.array([0]), fps=1 / g1.DT,
                             source={name: digest(path)})


def check_features(folder, env):
    labels = np.asarray(env.labels)
    reference = np.fromfile(folder / "labels.f32", "<f4").reshape(657, 11)
    np.testing.assert_array_equal(labels, reference)
    goal = np.asarray(env.goal_feat)
    expected = np.fromfile(folder / "goal.f32", "<f4").reshape(657, 68)
    # The independent FP32 frame transforms round differently from JAX.
    np.testing.assert_allclose(goal, expected, rtol=0.0, atol=1e-6, equal_nan=False)
    return float(np.max(np.abs(goal - expected)))


@contextmanager
def bindings(folder, model, cfg, evidence):
    """Keep the upstream trainer, verifier, physics, rates and rewards intact."""
    plant, pose = agibot_scene.build(folder, cfg)
    library = load_motion(folder, cfg, evidence["source_clip_sha256"])
    original = (scene.build_scene, g1.default_pose, g1.MODEL_ID,
                HoiTask.library, HoiEnv.contact_start_frames)
    settle = HoiEnv.contact_start_frames

    def checked_starts(env):
        evidence["max_abs_goal_error"] = check_features(folder, env)
        stats = settle(env)
        # Compare after the simulation. Do not inject any native reset decisions.
        mask = np.fromfile(folder / "valid.u8", "u1")
        np.testing.assert_array_equal(env.valid, mask)
        evidence["valid_starts"] = int(env.valid.sum())
        return stats

    try:
        scene.build_scene = lambda *_: plant
        g1.default_pose = lambda _: pose
        g1.MODEL_ID = model
        HoiTask.library = lambda _: library
        HoiEnv.contact_start_frames = checked_starts
        evidence["scene_sha256"] = hashlib.sha256(plant.xml.encode()).hexdigest()
        yield
    finally:
        (scene.build_scene, g1.default_pose, g1.MODEL_ID,
         HoiTask.library, HoiEnv.contact_start_frames) = original


def metadata(folder, model, source_sha):
    files = ("qpos.bin", "motion.f32", "labels.f32", "goal.f32", "valid.u8", "A3CarryPlant.mo")
    return {
        "adapter": "NablaPO HOI",
        "model": model,
        "source_clip_sha256": source_sha,
        "files": {name: digest(folder / name) for name in files},
        "adapter_sha256": digest(Path(__file__)),
        "scene_adapter_sha256": digest(Path(agibot_scene.__file__)),
        "gains_sha256": digest(agibot_scene.GAIN_FILE),
        "layout_sha256": digest(agibot_scene.LAYOUT_FILE),
        "robot": "A3 Ultra P1 with welded finger and neck joints, combined link inertias",
        "geometry": "33 reduced robot primitives including seven per sole, 536 explicit pairs",
        "drive": "29 SONIC PD gains, MJCF joint damping and effort limits, zero armature, joint-range commands",
        "motion": "OmniRetarget bilateral palm retarget at 30 Hz, independently resampled to 50 Hz",
        "role_names": "G1 anatomical aliases retained for the upstream observation and contact layout",
    }


def main(mode, directory, model, source_sha, *args):
    folder = Path(directory)
    info = metadata(folder, model, source_sha)
    if mode == "train":
        config = Path(args[0])
        target = Path(args[args.index("--out") + 1])
    elif mode == "score":
        target = Path(args[0])
        config = target / "config.resolved.toml"
    elif mode == "capture":
        config = Path("configs/demos/hoi_box.toml")
    else:
        raise ValueError("expected train, score or capture")
    cfg = resolve(config).config.task
    with bindings(folder, model, cfg, info):
        print(f"External AgiBot adaptation of NablaPO HOI ({mode})", flush=True)
        if mode == "capture":
            from controls import capture

            output, order = args
            capture(output, order, cfg, info)
        elif mode == "train":
            rc = train(list(args))
            if rc or info.get("valid_starts") != 627:
                raise RuntimeError("incomplete A3 HOI training or contact-start check")
            (target / "agibot.json").write_text(json.dumps(info, sort_keys=True, indent=2) + "\n")
        else:
            recorded = json.loads((target / "agibot.json").read_text())
            if any(recorded.get(k) != v for k, v in info.items()):
                raise ValueError("A3 evaluator inputs differ from the reference")
            sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
            from score_native import main as score

            score(*args)


if __name__ == "__main__":
    main(*sys.argv[1:])
