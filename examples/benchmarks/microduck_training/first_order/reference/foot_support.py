# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Geometric support at the recorded decisions, independent of contact forces and reward."""

import mujoco as mj
import numpy as np

GAP_M = .001


def support(gaps):
    """Count changes of side between single-support samples, ignoring intervening flight or stance."""
    if gaps.ndim != 2 or gaps.shape[1] != 2 or not np.isfinite(gaps).all():
        raise ValueError("expected finite signed floor gaps for two feet")
    near = gaps <= GAP_M
    single = near[:, 0] != near[:, 1]
    side = near[single, 0]
    return dict(threshold_m=GAP_M, peak_clearance_m=float(gaps.max(initial=0.)),
                single_support_decisions=int(side.size),
                support_switches=int(np.count_nonzero(side[1:] != side[:-1])))


def measure(model, pairs, poses):
    """Reconstruct both soles using the pinned floor/sphere pairs. No integration or retiming."""
    plane, spheres = model.pair_geom1[pairs], model.pair_geom2[pairs]
    if (len(np.unique(plane)) != 1 or model.geom_type[plane[0]] != mj.mjtGeom.mjGEOM_PLANE
            or len(np.unique(spheres)) != 8 or not np.all(model.geom_type[spheres] == mj.mjtGeom.mjGEOM_SPHERE)):
        raise ValueError("expected one floor and eight distinct spherical foot geoms")
    body = model.geom_bodyid[spheres]
    feet, counts = np.unique(body, return_counts=True)
    if not np.array_equal(counts, [4, 4]):
        raise ValueError("expected four spheres per foot")
    soles = np.stack([spheres[body == foot] for foot in feet])
    floor = plane[0]
    data = mj.MjData(model)
    gaps = np.empty((len(poses), 2))
    for i, pose in enumerate(poses):
        data.qpos[:] = pose
        mj.mj_fwdPosition(model, data)
        normal = data.geom_xmat[floor].reshape(3, 3)[:, 2]
        delta = data.geom_xpos[soles] - data.geom_xpos[floor]
        gaps[i] = (delta @ normal - model.geom_size[soles, 0]).min(axis=1)
    return support(gaps)
