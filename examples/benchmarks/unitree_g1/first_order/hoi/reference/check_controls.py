# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""CPU-only regression of both carry control probes and their contact coverage."""

import argparse
from hashlib import sha256
import json
import os
from pathlib import Path
import tomllib
from types import SimpleNamespace

import numpy as np

import controls

# Pin inputs and cotangent seeds. Outputs are recomputed on the chosen GPU.
G1_INPUTS = {
    "perturbed": "50275bc4830145a40c159f6ff1130174e4e52ba40f1d5fc83b2c6e96885bd7b2",
    "bounds": "35fa45bf900f3b263e6f9f3f2145b1e151d86bc2f69493d37b39e127c045229a",
}
A3_INPUTS = {
    "perturbed": "0a44d9d5125e2bfe9b220fed1e224b14100df5290cdf1dabac1fb251fe3ca85c",
    "bounds": "f12a9ace342fe2f3667b46f1e891b33b6a014b5bbbc8b8145fe8d6ec2750f684",
}
LAYOUT = {"pairs": (536, 4), "input": (2624, 238), "contacts": (2624, 64, 9),
          "implicit": (2624, 902), "constraint": (2624, 1181), "step1": (2624, 242), "step4": (2624, 254)}


def field(folder, name, record):
    raw = (folder / f"{name}.bin").read_bytes()
    if sha256(raw).hexdigest() != record[name]:
        raise ValueError(f"changed {name} in {folder}")
    values = np.frombuffer(raw, "<f4").reshape(LAYOUT[name])
    if not np.isfinite(values).all():
        raise ValueError(f"nonfinite {name}")
    return values


def compare(folder, ordered, name, arrays, source, inputs):
    record = tomllib.loads((folder / "capture.toml").read_text())
    info = json.loads((folder / "probe.json").read_text())
    if any(info.get(k) != v for k, v in source.items()) or "actor" in record:
        raise ValueError(f"wrong control provenance in {folder}")
    if sha256(info["probe"].encode()).hexdigest() != record["protocol"]:
        raise ValueError("changed protocol")
    expected = ("forest", "1.0.5", 2624, 5, "ordered" if ordered else "default", inputs[name])
    keys = ("engine", "version", "worlds", "iterations", "order", "input")
    if tuple(record[k] for k in keys) != expected:
        raise ValueError(f"changed reference input or deployment in {folder}")
    data = {k: field(folder, k, record) for k in LAYOUT}
    np.testing.assert_array_equal(data["input"].view("<u4"), arrays.view("<u4"))
    if sha256(arrays[:, 125:154].tobytes()).hexdigest() != record["control_sha256"]:
        raise ValueError("wrong command digest")
    contacts = (data["contacts"][:, :, 2] < 0).sum(axis=1)
    np.testing.assert_array_equal(contacts, data["step1"][:, 126])
    np.testing.assert_array_equal(data["step1"][:, 125:129], data["step4"][:, 125:129])
    if name == "bounds":
        for key, t in (("step1", 1), ("step4", 4)):
            if info[key] != controls.check_bounds(data[key], t, ordered):
                raise ValueError(f"changed {key} boundary check")
    return record, data


def projections(model, data):
    """Locate exercised sphere/shaft projection branches using CPU MuJoCo kinematics."""
    import mujoco as mj

    ids = data["contacts"][:, :, 0].astype(int)
    if np.any((ids < 0) | (ids >= model.npair)):
        raise ValueError("invalid contact index")
    active = data["contacts"][:, :, 2] < 0
    pair = data["pairs"][:, :2].astype(int)
    np.testing.assert_array_equal(pair, np.column_stack([model.pair_geom1, model.pair_geom2]))
    kinds = model.geom_type[pair]
    matches = (kinds[:, 0] == mj.mjtGeom.mjGEOM_SPHERE) & (kinds[:, 1] == mj.mjtGeom.mjGEOM_CAPSULE)
    pose = mj.MjData(model)
    hit, interior = set(), set()
    for row, slot in zip(*np.where(active & matches[ids]), strict=True):
        pose.qpos[:] = data["input"][row, :43]
        mj.mj_forward(model, pose)
        a, b = pair[ids[row, slot]]
        axis = pose.geom_xmat[b].reshape(3, 3)[:, 2] * model.geom_size[b, 1]
        offset = pose.geom_xpos[a] - (pose.geom_xpos[b] - axis)
        line = 2 * axis
        t = offset.dot(line) / (line.dot(line) + 1e-6)
        hit.add(int(row))
        if 0 <= t < 1:
            interior.add(int(row))
    return len(hit), sorted(interior)


def validate(folder, task, stock):
    from agibot import agibot_scene, digest, g1, metadata, resolve

    cfg = resolve("nablapo:demos/hoi_box.toml").config.task
    if stock:
        scene, source = controls.g1_source(cfg, task)
        inputs = G1_INPUTS
    else:
        scene, _ = agibot_scene.build(task, cfg)
        clip, = cfg.clips
        raw = Path(os.environ["OMNIRETARGET_DIR"]) / f"{clip}.npz"
        source = metadata(task, "agibot-a3-ultra-p1-carry", digest(raw))
        source["scene_sha256"] = sha256(scene.xml.encode()).hexdigest()
        inputs = A3_INPUTS
    model = scene.model
    source["generator_sha256"] = digest(Path(controls.__file__))
    motion = np.fromfile(task / "motion.f32", "<f4").reshape(657, 84)
    lo, hi = model.actuator_ctrlrange.astype("<f4").T
    scale = .25 * g1.effort_limits(model) / model.actuator_gainprm[:, 0]
    env = SimpleNamespace(ref_qpos=motion[:, :43], ref_qvel=motion[:, 43:],
                          action_scale=scale.astype("<f4"), ctrl_lo=lo, ctrl_hi=hi)
    seeds = np.random.default_rng(5489).standard_normal((2624, 84), dtype=np.float32)
    for make in (controls.perturbed, controls.bounds):
        name = make.__name__
        expected = np.column_stack((*make(env), seeds))
        root = folder / name
        for ordered in (False, True):
            path = root / "ordered" if ordered else root
            record, data = compare(path, ordered, name, expected, source, inputs)
            if ordered:
                controls.compare_orders(root, record)
            if not stock and make is controls.bounds:
                exposure = projections(model, data)
                if exposure != (14, [1160, 1161, 1184, 1185, 1350, 1351, 1378, 1379]):
                    raise ValueError(f"unexpected sphere/shaft coverage {exposure}")
            print(f"Checked {path} including inputs, cotangents and file digests")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path)
    parser.add_argument("--task", type=Path, required=True)
    parser.add_argument("--g1", action="store_true")
    args = parser.parse_args()
    validate(args.folder, args.task, args.g1)
