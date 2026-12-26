# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Capture the live geometry and candidate queue for the native Newton replay."""

from contextlib import contextmanager
from unittest.mock import patch

import numpy as np
import warp as wp
from mujoco_warp._src.types import CamLightType, DisableBit

from broadphase_warp import PAIRS, THREADS, queue_records, reference_kernel


def attachment_frames(data, worlds):
    """Flatten the per-site and per-light vectors, retaining the world dimension."""
    frames = {}
    for name in ("site_xpos", "site_xquat", "light_xpos", "light_xdir"):
        values = getattr(data, name)[:worlds].numpy().reshape(worlds, -1)
        if values.dtype != np.dtype("<f4") or not np.isfinite(values).all():
            raise RuntimeError(f"Expected finite binary32 values for {name}")
        frames[name] = values
    return frames


class Collision:
    def __init__(self, model, data):
        self.kernel = reference_kernel(model)
        self.capacity = data.naconmax
        self.worlds = data.nworld
        block, grid = wp.get_suggested_block_size(self.kernel, data.geom_xpos.device)
        self.enabled = not (int(model.opt.disableflags) & DisableBit.CONTACT)
        self.constants = {
            "broadphase_max_blocks": np.int32(8 * block * grid // THREADS),
            "collision_enabled": self.enabled,
        }
        for name in ("geom_type", "geom_bodyid", "nxn_geom_pair_filtered", "nxn_pairid_filtered",
                     "geom_priority", "geom_condim", "site_bodyid", "light_bodyid",
                     "light_targetbodyid", "light_mode"):
            self.constants[name] = getattr(model, name).numpy().astype("<i4", copy=False)
        modes = self.constants["light_mode"]
        tracking = modes == CamLightType.TARGETBODYCOM
        if ((model.nsite, model.nlight) != (4, 2) or np.count_nonzero(tracking) != 1
                or np.any((modes != CamLightType.FIXED) & ~tracking)
                or np.any(self.constants["light_targetbodyid"][tracking] < 0)):
            raise RuntimeError("Expected four SONIC sites and one fixed and one center-tracking light")
        for name in ("site_pos", "site_quat", "light_pos", "light_dir"):
            values = getattr(model, name).numpy()
            if values.shape[0] != 1 or values.dtype != np.dtype("<f4"):
                raise RuntimeError(f"Expected one binary32 model instance for {name}")
            self.constants[name] = values[0].ravel()
        for name in ("geom_dataid", "mesh_vertadr", "mesh_vertnum", "mesh_graphadr", "mesh_vert", "mesh_graph",
                     "mesh_polyadr", "mesh_polynum", "mesh_polynormal", "mesh_polyvertadr", "mesh_polyvertnum",
                     "mesh_polyvert", "mesh_polymapadr", "mesh_polymapnum", "mesh_polymap"):
            self.constants[name] = getattr(model, name).numpy()
        self.constants["ccd_tolerance"] = model.opt.ccd_tolerance.numpy()
        for name in ("geom_pos", "geom_quat", "geom_aabb", "geom_rbound", "geom_margin",
                     "geom_gap", "geom_size", "geom_friction", "geom_solref", "geom_solimp"):
            data = getattr(model, name).numpy()
            if data.shape[0] != 1:
                raise RuntimeError(f"Expected one model instance for {name}")
            self.constants[name] = data[0]
        self.pending = None

    @contextmanager
    def record(self):
        launch = wp.launch

        def dispatch(kernel, *args, **kwargs):
            result = launch(kernel, *args, **kwargs)
            if kernel is self.kernel:
                if self.pending is not None or kwargs["dim"] != (self.worlds, PAIRS):
                    raise RuntimeError("Unexpected pinned broadphase launch")
                outputs = kwargs["outputs"]
                entries = int(outputs[0].numpy()[0])
                if not 0 <= entries <= self.capacity:
                    raise RuntimeError("The pinned broadphase queue overflowed")
                records = queue_records(outputs, entries)
                local = records[records[:, 0] == 0, 1:]
                padded = np.full((PAIRS, 4), -1, dtype="<i4")
                padded[:len(local)] = local
                self.pending = {"broadphase_pairs": padded, "broadphase_count": np.int32(len(local))}
            return result

        with patch.object(wp, "launch", dispatch):
            yield

    def snapshot(self, data, batch_worlds=0):
        if self.pending is None and self.enabled:
            raise RuntimeError("Expected a candidate queue before the Newton solve")
        result = self.pending if self.pending is not None else {
            "broadphase_pairs": np.full((PAIRS, 4), -1, dtype="<i4"),
            "broadphase_count": np.int32(0),
        }
        self.pending = None
        result.update({name: getattr(data, name)[0:1].numpy()[0].ravel()
                       for name in ("geom_xpos", "geom_xquat")})
        for name, values in attachment_frames(data, batch_worlds or 1).items():
            result[name] = values[0]
            if batch_worlds:
                result[f"batch_{name}"] = values
        return result
