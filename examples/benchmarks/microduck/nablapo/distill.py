# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Offline Velocity2 teacher transfer to the 14-servo BAM ∇PO diagnostic."""

import argparse
import ctypes
import hashlib
import json
import os
from pathlib import Path
import sys
import xml.etree.ElementTree as ET

import numpy as np
import torch
from torch import nn


# Pollen microduck_rl 2f1f76b, src/mjlab_microduck/robot/microduck_constants.py
# https://github.com/pollen-robotics/microduck_rl/tree/2f1f76bc6abb4df32ebf46510215b3d2c497c2b9
HOME = np.array([0, -.0873, -.4579, -.0049, .4530, .3491, .3491,
                 0, 0, 0, .0873, .4579, .0049, -.4530], np.float32)
MOTORS = len(HOME)
WORLDS, STEPS, UPDATES = 64, 160, 3500
BOUND = 1.6  # Pre-tanh demonstration limit, independent of the learner's target limit.
# Host walk wire format in rumoca-exec-cuda/examples/microduck_first_order/runtime.rs.
Q, V, OBS = 21, 20, 51
SEED = Q + 3 * V + 2 + MOTORS
STATE = SEED + V
COMMAND = STATE + MOTORS
IN_WORDS = COMMAND + 3 + SEED + OBS + 1
OUT_WORDS = STATE + OBS + 2 + 3 * MOTORS + SEED + 1


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def select_teacher(bundle, run):
    """Default to the published actor. Local actors must belong to a scored pair."""
    if run is None:
        return (bundle / "model_3750.pt",
                "702c01bd02aeda1d7869390342e00298193e7071d475f3776e0a6eedfc5c8209")
    if run.name not in ("native", "stock"):
        raise ValueError("Expected a native or stock directory from microduck-teacher --paired")
    sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
    try:
        from teacher_report import compare_policies
    finally:
        sys.path.pop(0)
    pair = run.parent
    report = compare_policies(pair/"native", pair/"stock", pair/"score-native", pair/"score-stock")
    score = report["held_out"]["rumoca" if run.name == "native" else "rsl_rl"]
    return run / f"model_{score['iteration']}.pt", score["checkpoint_sha256"]


def sources(args):
    # Release 441tzs6d_3750 and the 4-sphere-per-foot model in NablaEngine ac6f419.
    checkpoint, expected = select_teacher(args.bundle, args.teacher_run)
    pollen = args.pollen / "src/mjlab_microduck/robot/microduck/robot_walk_backlash.xml"
    plant = args.engine / "fixtures/robots/microduck/microduck_spheres4.xml"
    pins = {
        args.bundle / "bundle.json": "603199affa8937ff765e63e64c4dbba3fd94df1b0917bac1193ffdb02cffdb36",
        checkpoint: expected,
        pollen: "43686e85bf0fa0c77c89673d546c483d4a22d06a9c81fff3a673bfe9aae36d0d",
        plant: "b4dcf7a3d889e9ba8d02d3e4be5b479621313ba6cdd8d5f6219c047779b66f39",
        plant.with_suffix(".json"): "0660b058aa1260f9545d70d4ac2160cecd82339ef7596fe41a7f9ad78aae876e",
    }
    for path, sha in pins.items():
        if digest(path) != sha:
            raise ValueError(f"unexpected release input {path}")
    robot = ET.parse(plant)
    hinges = [j for j in robot.findall(".//worldbody//joint") if j.get("name") and j.get("type") != "free"]
    servos = [j for j in ET.parse(pollen).findall(".//worldbody//joint")
              if j.get("name") and not j.get("name").startswith("passive_")]
    names = [j.attrib["name"] for j in servos]
    if (len(names) != MOTORS or names != [j.attrib["name"] for j in hinges]
            or names != [a.attrib["joint"] for a in robot.findall("actuator/*")]):
        raise ValueError("incompatible servo order")
    for a, b in zip(servos, hinges, strict=True):
        np.testing.assert_allclose(np.fromstring(a.get("axis", "0 0 1"), sep=" "),
                                   np.fromstring(b.get("axis", "0 0 1"), sep=" "), atol=2e-5)
    pose = np.asarray(json.loads(plant.with_suffix(".json").read_text())["init_qpos"], np.float32)
    weights = torch.load(checkpoint, map_location="cpu", weights_only=True)["actor_state_dict"]
    return weights, pose, {p.name: sha for p, sha in pins.items()}


class Host:
    """Use the generated Rumoca map for every sample, including recurrent motor state."""

    def __init__(self, image):
        self.walk = ctypes.CDLL(str(image.resolve(strict=True))).walk
        i, p = ctypes.c_int, ctypes.c_void_p
        self.walk.restype = i
        self.walk.argtypes = [i, p, p, i, i, i]

    def __call__(self, mode, x):
        if x.dtype != np.float32 or x.shape != (WORLDS, IN_WORDS) or not x.flags.c_contiguous:
            raise ValueError("incorrect walker input layout")
        y = np.zeros((WORLDS, OUT_WORDS), np.float32)
        status = self.walk(mode, x.ctypes.data, y.ctypes.data, WORLDS, IN_WORDS, OUT_WORDS)
        if status or np.any(y[:, -1]) or not np.isfinite(y).all():
            raise ValueError(f"walker rejected the batch at mode {mode}, status {status}")
        return y


def teacher(weights, x):
    z = (x - weights["obs_normalizer._mean"]) / (weights["obs_normalizer._std"] + .01)
    for layer in (0, 2, 4, 6):
        z = z @ weights[f"mlp.{layer}.weight"].T + weights[f"mlp.{layer}.bias"]
        if layer != 6:
            z = np.where(z > 0, z, np.expm1(np.minimum(0, z)))
    return z


def check_teacher(weights):
    """Validate the release mean action path independently of the plant."""
    z = torch.randn((WORLDS, 61), generator=torch.Generator().manual_seed(0))
    x = z * weights["obs_normalizer._std"] + weights["obs_normalizer._mean"]
    y = (x - weights["obs_normalizer._mean"]) / (weights["obs_normalizer._std"] + .01)
    for i in (0, 2, 4, 6):
        y = nn.functional.linear(y, weights[f"mlp.{i}.weight"], weights[f"mlp.{i}.bias"])
        if i != 6:
            y = nn.functional.elu(y)
    params = {k: v.numpy() for k, v in weights.items()}
    np.testing.assert_allclose(teacher(params, x.numpy()), y.numpy(), atol=5e-6, rtol=0)
    return params


def target(raw, neutral):
    # Pollen specifies radian offsets. BAM uses q0 + 0.5*tanh(action).
    limit = np.tanh(BOUND)
    scaled = 2 * (raw + HOME - neutral)
    return np.arctanh(np.clip(scaled, -limit, limit).astype(np.float32))


def demonstrate(host, weights, q0):
    x = np.zeros((WORLDS, IN_WORDS), np.float32)
    x[:, :STATE] = host(0, x)[:, :STATE]
    np.testing.assert_array_equal(x[:, :Q], np.broadcast_to(q0, (WORLDS, Q)))
    x[:, COMMAND] = .25
    # Independent training resets and perturbations. The held-out bank stays in evaluate.py.
    rng = np.random.default_rng(0)
    noise = rng.choice([.02, .05, .10, .15], WORLDS)
    x[:, [21, 22, 24, 25]] += rng.normal(size=(WORLDS, 4)) * np.float32([.015, .015, .125, .125])
    draws = np.random.default_rng(40)
    context = np.zeros((WORLDS, 61), np.float32)
    context[:, 20:34] = x[:, 27:41]
    observations, targets = [], []
    for _ in range(STEPS):
        obs = host(1, x)[:, STATE:STATE + OBS]
        # Gyro, gravity, joint offsets, lagged velocity, teacher's previous output,
        # velocity command, then neutral head and body requests.
        context[:, :6] = obs[:, 3:9]
        context[:, 6:20] = x[:, 7:Q] - HOME
        context[:, 48:51] = obs[:, :3]
        raw = teacher(weights, context)
        desired = target(raw, q0[7:Q])
        observations.append(obs)
        targets.append(desired)
        context[:, 20:34] = x[:, 27:41]
        context[:, 34:48] = raw
        x[:, STATE:COMMAND] = desired + noise[:, None] * draws.standard_normal(raw.shape)
        result = host(2, x)
        if np.any(result[:, STATE + OBS + 1]):
            raise ValueError("incomplete teacher rollout")
        x[:, :STATE] = result[:, :STATE]
    return np.concatenate(observations), np.concatenate(targets)


def normalize(weights):
    # Keep all 51 learner inputs. Transplant the teacher's scale before fitting
    # so nearly constant gravity channels cannot amplify rounding noise.
    order = [48, 49, 50, *range(48)]
    scale = torch.ones(OBS)
    scale[23:37] = .05
    scale[37:] = 2.
    mean = weights["obs_normalizer._mean"][0, order] * scale
    variance = ((weights["obs_normalizer._std"][0, order] + .01) * scale).square()
    return mean, variance


def fit(weights, samples, targets):
    torch.manual_seed(0)
    x, y = torch.from_numpy(samples), torch.from_numpy(targets)
    mean, variance = normalize(weights)
    z = ((x - mean) / torch.sqrt(variance + 1e-8)).clamp(-10., 10.)
    net = nn.Sequential(nn.Linear(OBS, 64), nn.SiLU(), nn.Linear(64, 64), nn.SiLU(), nn.Linear(64, MOTORS))
    opt = torch.optim.Adam(net.parameters(), lr=.003)
    schedule = torch.optim.lr_scheduler.CosineAnnealingLR(opt, T_max=UPDATES, eta_min=.0001)
    for _ in range(UPDATES):
        rows = torch.randint(len(y), (256,))
        loss = (net(z[rows]) - y[rows]).square().mean()
        opt.zero_grad()
        loss.backward()
        opt.step()
        schedule.step()
    with torch.no_grad():
        rmse = (.5 * net(z).tanh() - .5 * y.tanh()).square().mean().sqrt().item()
        layers = [[layer.weight.T.tolist(), layer.bias.tolist()] for layer in net[::2]]
    actor = {"net": layers, "obs_norm": [mean.tolist(), variance.tolist()]}
    return {"count": len(x), "actor": actor}, rmse


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--teacher-run", type=Path, metavar="PAIR/ARM",
                        help="Use the scored native or stock actor from a paired Velocity2 run")
    for name in ("pollen", "bundle", "engine", "walk", "out"):
        parser.add_argument("--" + name, type=Path, required=True)
    args = parser.parse_args()
    if torch.__version__.split("+")[0] != "2.9.1":
        parser.error("use Pollen's torch 2.9.1 environment")
    torch.set_num_threads(1)
    torch.set_num_interop_threads(1)
    weights, q0, pins = sources(args)
    args.out.mkdir(parents=True, exist_ok=False)
    host = Host(args.walk)
    samples, targets = demonstrate(host, check_teacher(weights), q0)
    np.savez(args.out / "demonstrations.npz", obs=samples, target=targets)
    policy, rmse = fit(weights, samples, targets)
    path = args.out / "actor.json"
    path.write_text(json.dumps(policy, allow_nan=False))
    receipt = dict(inputs=pins, walk_sha256=digest(args.walk), actor_sha256=digest(path),
                   torch=torch.__version__, numpy=np.__version__, worlds=WORLDS, steps=STEPS,
                   optimizer_steps=UPDATES, control_rmse_rad=rmse, command=[.25, 0, 0], seed=0,
                   raw_bound=BOUND, openblas_threads=os.getenv("OPENBLAS_NUM_THREADS"))
    if args.teacher_run is not None:
        receipt["paired_teacher"] = args.teacher_run.name
    (args.out / "distillation.json").write_text(json.dumps(receipt, indent=2, allow_nan=False) + "\n")
    print(f"wrote {path}, {len(samples)} examples, control RMSE {rmse:.5f} rad")


if __name__ == "__main__":
    main()
