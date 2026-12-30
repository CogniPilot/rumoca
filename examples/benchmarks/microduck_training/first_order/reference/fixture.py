# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Read the pinned upstream model, including its prepared BAM parameters."""

import hashlib
import json
import importlib.metadata as metadata
from pathlib import Path
import subprocess
import sys

import numpy as np

ENGINE = "ac6f419878f4da47dfe6859a8316b5a409fbd656"
PO = "7519cca7154688844a46f1864e962f509298730f"
COMMAND = (0.25, 0., 0.)
LIMIT = 250
DT = .020
NU = 14


def checkout(path, expected):
    """Require the actual Git tree used by the external arm."""
    path = Path(path).resolve(strict=True)
    git = ["git", "-C", str(path)]
    revision = subprocess.check_output([*git, "rev-parse", "HEAD"], text=True).strip()
    if revision != expected:
        raise ValueError(f"{path} at {revision}, require {expected}")
    subprocess.run([*git, "diff", "--exit-code", "--quiet", "HEAD", "--"], check=True)
    if subprocess.check_output([*git, "ls-files", "--others", "--exclude-standard", "--",
                                "scripts", "src", "fixtures/robots/microduck"]):
        raise ValueError(f"{path} has untracked reference sources or models")
    sys.path.insert(0, str(path / "src"))
    return path


def packages(root):
    """Use the environment pinned in this revision of NablaPO."""
    if sys.version_info[:2] != (3, 12):
        raise ValueError("the reference environment uses Python 3.12")
    versions = {}
    for line in (root / "requirements-lock.txt").read_text().splitlines():
        if line and not line.startswith("#"):
            key, expected = line.split("==")
            versions[key] = metadata.version(key)
            if versions[key] != expected:
                raise ValueError(f"need {line}, found {versions[key]}")
    return versions


def engine_record():
    """Identify the FFI binary and options actually selected by the stock engine."""
    from nablaengine import jax_ffi
    info = jax_ffi.init()
    keys = ("key", "version", "arch", "arch_flags", "adj_stage", "engine", "forward", "forward_defines",
            "forward_unit", "consts_sha256", "act_words", "rec_words", "clamp_implicit", "tree_chol")
    return dict(binary_sha256=hashlib.sha256(Path(info["path"]).read_bytes()).hexdigest(),
                **{k: info.get(k) for k in keys})


def load(engine):
    root = checkout(engine, ENGINE)
    sys.path.insert(0, str(root / "scripts"))
    from bam_check import MICRODUCK, load
    from nablaengine.actuators import Bam, bam

    m, pairs, com, q0, sub = load("microduck")
    if (m.nu, m.nq, m.nv, len(pairs), sub, m.opt.iterations, m.opt.ls_iterations) != (14, 21, 20, 8, 4, 10, 20):
        raise ValueError("unexpected upstream fixture")
    if sub * m.opt.timestep != DT or not np.all(m.pair_friction[pairs, 0] == m.pair_friction[pairs[0], 0]):
        raise ValueError("unexpected control timestep or per-pair friction")
    servo = Bam(max_current="firmware")
    state = bam.initial_state(m.nv, 1, vin0=7.4, drop=0.1)[0]
    assets = {str(p.relative_to(root)): hashlib.sha256(p.read_bytes()).hexdigest()
              for p in (MICRODUCK.with_suffix(".xml"), MICRODUCK.with_suffix(".json"),
                        bam.PARAMS_DIR / "xl330/m6.json")}
    return m, pairs, com, q0, sub, servo, state, assets


def inputs():
    """One neutral, one excited, one airborne and one falling lane."""
    t, lane, j = np.indices((8, 4, NU))
    raw = .19 * np.sin(.3 * t + .17 * j + lane)
    raw[:, 0] = 0.
    raw[2, 1, 2:5] = [1.8, -2., .8]
    return raw.astype(np.float32)


def initial(q0, a0):
    q = np.tile(q0, (4, 1))
    q[2, 2] += .15
    q[3, 2] += .06
    q[3, 3:7] = np.array([.8, 0., .6, 0.])
    v = np.zeros((4, 20))
    v[3, 2] = -.8
    return dict(qpos=q, qvel=v, warm=np.zeros_like(v), act=np.tile(a0, (4, 1)), previous=np.zeros((4, NU)))


def dump(path, obj):
    with Path(path).open("x", encoding="utf-8") as out:
        json.dump(obj, out, default=lambda x: np.asarray(x).tolist(), allow_nan=False, sort_keys=True)
        out.write("\n")


def model_parameters(m):
    fields = ("qpos0 body_parentid body_mass body_inertia body_pos body_quat body_ipos body_iquat "
              "dof_armature dof_damping dof_frictionloss dof_invweight0 body_invweight0 dof_solref dof_solimp "
              "jnt_axis jnt_range jnt_pos jnt_actfrcrange jnt_solref jnt_solimp geom_quat geom_pos geom_size "
              "geom_bodyid pair_geom1 pair_geom2 pair_friction pair_solimp pair_solref actuator_gainprm "
              "actuator_biasprm actuator_ctrlrange actuator_ctrllimited").split()
    options = ("timestep", "iterations", "ls_iterations", "tolerance", "ls_tolerance", "impratio", "cone",
               "gravity", "integrator", "solver")
    return dict(meaninertia=m.stat.meaninertia, options={k: getattr(m.opt, k) for k in options},
                **{k: getattr(m, k).copy() for k in fields})


def cpu(engine, output):
    """Independent float64 MuJoCo C diagnostic. No resets, policy or timing."""
    m, pairs, com, q0, sub, servo, a0, assets = load(engine)
    import mujoco
    from nablaengine.actuators import bam

    ref = bam.Reference(m, servo)
    params = model_parameters(ref.m)
    frames, s = [], initial(q0, a0)
    for raw in inputs():
        action = np.tanh(raw.astype(float))
        ctrl = q0[7:] + .5 * action
        rows = [ref.step(*row, sub) for row in zip(s["qpos"], s["qvel"], s["warm"], ctrl, s["act"], strict=True)]
        after = dict(zip(("qpos", "qvel", "warm", "act"), map(np.stack, zip(*rows)), strict=True))
        after["previous"] = action
        frames.append(dict(state=s, raw=raw, action=action, ctrl=ctrl, next=after))
        s = after
    dump(output, dict(engine=ENGINE, backend="mujoco-bam-reference-f64", mujoco=mujoco.__version__,
                      assets=assets, parameters=params, bam=ref.p, servo=ref.sv, frames=frames,
                      q0=q0, foot_pairs=pairs, com_body=com, substeps=sub))


if __name__ == "__main__":
    import argparse
    parser = argparse.ArgumentParser(description=cpu.__doc__)
    parser.add_argument("engine", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    cpu(args.engine, args.output)
