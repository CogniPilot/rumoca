# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Freeze the pinned SONIC 089 free-motion dynamics inputs and stage outputs."""

import argparse
import hashlib
import json
from pathlib import Path

import mujoco_warp as mjw
from mujoco_warp._src import smooth
from mujoco_warp._src.types import DeterminismType
import numpy as np
import warp as wp

from reference import STEPS, check_gpu_versions, gpu_data, load, start_state


MODEL_FIELDS = {
    "qpos0": "<f4",
    "body_parentid": "<i4",
    "body_jntnum": "<i4",
    "body_jntadr": "<i4",
    "body_pos": "<f4",
    "body_quat": "<f4",
    "jnt_type": "<i4",
    "jnt_qposadr": "<i4",
    "jnt_pos": "<f4",
    "jnt_axis": "<f4",
    "body_branches": "<i4",
    "body_branch_start": "<i4",
    "body_ipos": "<f4",
    "body_iquat": "<f4",
    "body_mass": "<f4",
    "body_subtreemass": "<f4",
    "body_subtreenum": "<i4",
    "body_rootid": "<i4",
    "body_inertia": "<f4",
    "jnt_dofadr": "<i4",
    "jnt_bodyid": "<i4",
    "dof_bodyid": "<i4",
    "dof_parentid": "<i4",
    "dof_armature": "<f4",
    "M_rownnz": "<i4",
    "M_rowadr": "<i4",
}

STATE_FIELDS = ("qpos", "xpos", "xquat", "xanchor", "xaxis", "xipos", "xiquat",
                "subtree_com", "cinert", "cdof", "crb", "M")


def write_model(model, output):
    for field, dtype in MODEL_FIELDS.items():
        values = np.ascontiguousarray(getattr(model, field).numpy(), dtype=dtype)
        (output / f"{field}.bin").write_bytes(values.tobytes())


def capture(xml, output, worlds):
    check_gpu_versions()
    digest = hashlib.sha256(xml.read_bytes()).hexdigest()
    if digest != "2be200da3c8c4a994f2fc4a97ee6648aa6f2d266e36f0dcc5265bf63edb9bac1":
        raise ValueError("Expected the pinned SONIC 089 deployment MJCF")
    model = load(xml)
    initial = start_state(model, "free")
    with wp.ScopedDevice("cuda:0"):
        gpu_model, data = gpu_data(model, initial, worlds)
        gpu_model.opt.deterministic = DeterminismType.ALL
        if (gpu_model.nbody, gpu_model.njnt, gpu_model.nv, gpu_model.nbranch, data.M.shape[1]) != (47, 44, 61, 11, 654):
            raise ValueError("Unexpected SONIC 089 deployment dimensions")
        output.mkdir()
        write_model(gpu_model, output)
        rng = np.random.default_rng(157)
        with (output / "samples.bin").open("wb") as stream:
            for step in range(STEPS):
                if step % 4 == 0:
                    wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
                smooth.kinematics(gpu_model, data)
                smooth.com_pos(gpu_model, data)
                smooth.crb(gpu_model, data)
                for field in STATE_FIELDS:
                    values = np.ascontiguousarray(getattr(data, field).numpy(), dtype="<f4")
                    stream.write(values.tobytes())
                mjw.step(gpu_model, data)
        (output / "reference.json").write_text(json.dumps({
            "model_sha256": digest,
            "worlds": worlds,
            "steps": STEPS,
            "branch_entries": gpu_model.body_branches.size,
            "state_fields": STATE_FIELDS,
        }, indent=2) + "\n")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--worlds", type=int, default=320)
    args = parser.parse_args()
    if args.worlds <= 0:
        parser.error("--worlds must be positive")
    capture(args.xml.resolve(), args.output, args.worlds)
