# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Bind the Velocity2 collision queue and audit its contents independently of append order."""

import copy

import numpy as np
import torch


TERRAIN = 1777
GEOMS = 1852
PAIRS = 3558
CAPACITY = 200
PAIR_FIELDS = ("collision_worldid", "collision_pair", "collision_pairid")


def model_arrays(model):
    """Materialize immutable collision geometry once. Keep moving poses separate."""
    from mujoco_warp._src.types import BroadphaseType, DisableBit
    import warp as wp

    if (model.ngeom != GEOMS or model.opt.broadphase != BroadphaseType.NXN
            or model.opt.broadphase_filter != 11 or model.opt.disableflags & (
                DisableBit.CONSTRAINT | DisableBit.CONTACT)):
        raise ValueError("Expected the Velocity2 filtered sphere and oriented-box broadphase")

    def tensor(key):
        return wp.to_torch(getattr(model, key))

    radius, box = tensor("geom_rbound"), tensor("geom_aabb")
    if (tuple(radius.shape) != (1, GEOMS) or tuple(box.shape) != (1, GEOMS, 2, 3)
            or not torch.all(radius > 0) or torch.any(tensor("geom_margin") != 0)
            or not torch.isfinite(box).all() or not torch.isfinite(radius).all()):
        raise ValueError("Expected positive shared bounding radii and zero margins")
    pos, quat = tensor("geom_pos"), tensor("geom_quat")
    unit = quat.new_tensor([1, 0, 0, 0])
    if (pos.shape[0] != 1 or quat.shape[0] != 1
            or torch.any(tensor("geom_bodyid")[:TERRAIN] != 1)
            or torch.any(tensor("body_parentid")[1] != 0)
            or torch.any(tensor("body_dofnum")[1] != 0)
            or torch.any(tensor("body_mocapid")[1] != -1)
            or torch.any(tensor("body_pos")[:, 1] != 0)
            or torch.any(tensor("body_quat")[:, 1] != unit)
            or torch.any(quat[0, :TERRAIN] != unit)
            or not torch.isfinite(pos).all()):
        raise ValueError("Expected axis-aligned fixed terrain on the welded terrain body")
    return dict(geom_type=tensor("geom_type"),
                geom_bounds=torch.cat((radius[0, :, None], box[0].reshape(GEOMS, 6)), dim=1),
                fixed_xpos=pos[0, :TERRAIN],
                fixed_xmat=torch.eye(3, device=pos.device, dtype=pos.dtype).repeat(TERRAIN, 1, 1),
                nxn_geom_pair_filtered=tensor("nxn_geom_pair_filtered"),
                nxn_pairid_filtered=tensor("nxn_pairid_filtered"))


def allocate(bindings, contacts=False):
    """One global append queue. Overflow rejects the step."""
    n = len(bindings.data["geom_xpos"])*CAPACITY
    device = bindings.data["geom_xpos"].device

    def integers(*shape):
        return torch.full(shape, -1, dtype=torch.int32, device=device)

    bindings.data.update(ncollision=integers(1), nacon=integers(1),
                         collision_worldid=integers(n), collision_pair=integers(n, 2),
                         collision_pairid=integers(n, 2))
    if contacts:
        bindings.data.update(candidate_index=integers(n),
                             contact=torch.full((n, 14), float("nan"), device=device))


def canonical(rows, worlds):
    """Sort (world, first geom, second geom, contact id, sensor id) together."""
    if rows.dtype != np.int32 or rows.ndim != 2 or rows.shape[1] != 5:
        raise ValueError("Invalid candidate queue layout")
    if (len(rows) > CAPACITY*worlds or np.any(rows[:, 0] < 0) or np.any(rows[:, 0] >= worlds)
            or np.any(rows[:, 1] < 0) or np.any(rows[:, 1] >= rows[:, 2])
            or np.any(rows[:, 2] < TERRAIN) or np.any(rows[:, 2] >= GEOMS)):
        raise ValueError("Invalid candidate index or overflow")
    ordered = rows[np.lexsort(rows[:, 2::-1].T)]
    if np.any(np.all(ordered[1:, :3] == ordered[:-1, :3], axis=1)):
        raise ValueError("Repeated collision candidate")
    return ordered


def candidates(data):
    n = int(data["ncollision"].item())
    if not 0 <= n <= len(data["collision_pair"]):
        raise ValueError("Invalid candidate count")
    return canonical(np.column_stack([data[k][:n].cpu().numpy() for k in PAIR_FIELDS]),
                     len(data["geom_xpos"]))


def capture_pairs(path, model, state, tick):
    """The stock collision graph releases its queue. Rebuild it at the same poses."""
    import warp as wp
    from mujoco_warp._src import collision_driver

    if state.naconmax != CAPACITY*state.nworld:
        raise ValueError("Unexpected global contact capacity")
    scratch = copy.copy(state)
    scratch.ncollision = wp.zeros_like(state.ncollision)
    ctx = collision_driver.create_collision_context(state.naconmax)
    collision_driver.nxn_broadphase(model, scratch, ctx)
    wp.synchronize_device(state.ncollision.device)
    n = int(scratch.ncollision.numpy()[0])
    if n != int(state.ncollision.numpy()[0]) or not 0 <= n <= state.naconmax:
        raise ValueError("Inconsistent replay of the collision queue")
    rows = np.column_stack([getattr(ctx, k).numpy()[:n] for k in PAIR_FIELDS])
    np.save(path / f"d{tick}_candidates.npy", canonical(rows, state.nworld))
    count = int(state.nacon.numpy()[0])
    if not 0 <= count <= state.naconmax:
        raise ValueError("Contact overflow")
    for key in ("worldid", "geom", "geomcollisionid", "dist", "pos", "frame", "dim", "friction", "solref",
                "solimp", "includemargin", "efc_address"):
        np.save(path / f"d{tick}_contact_{key}.npy", getattr(state.contact, key).numpy()[:count])
