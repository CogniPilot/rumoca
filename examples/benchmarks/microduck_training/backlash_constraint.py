"""Bind the sparse Velocity2 constraint rows and capture the stock 3.8.1 stage."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

import numpy as np
import torch

from backlash_broadphase import CAPACITY

COUNTS = ("ne", "nf", "nl", "nefc")
CONTACT = ("efc_address", "friction", "solref", "solimp")
ROWS = "type id J_rownnz J_rowadr J_colind J pos margin D vel aref frictionloss Jqvel".split()
MATERIAL = "geom_priority geom_friction geom_solref geom_solimp".split()
LIMIT = "jnt_limited_slide_hinge_adr jnt_range jnt_margin jnt_solimp jnt_solref".split()


def model_arrays(model):
    """Guard the geometry mixing, regularization and active kernel set once."""
    import warp as wp
    from mujoco_warp._src.types import ConeType, DisableBit

    disabled = (DisableBit.CONSTRAINT | DisableBit.CONTACT | DisableBit.FRICTIONLOSS
                | DisableBit.LIMIT | DisableBit.REFSAFE)
    if (not model.is_sparse or model.npair or model.neq or model.ntendon or model.nflex
            or model.opt.cone != ConeType.PYRAMIDAL or model.nmaxpyramid != 4
            or model.opt.disableflags & disabled):
        raise ValueError("expected sparse rigid pyramidal constraints with reference safety")
    for key, value in (("geom_solmix", 1), ("geom_condim", 3), ("geom_margin", 0), ("geom_gap", 0)):
        if np.any(getattr(model, key).numpy() != value):
            raise ValueError(f"unsupported Velocity2 contact property {key}")
    arrays = {key: wp.to_torch(getattr(model, key)) for key in MATERIAL + LIMIT}
    arrays["impratio_invsqrt"] = wp.to_torch(model.opt.impratio_invsqrt)
    if not np.all(model.geom_solref.numpy()[:, :, 0] > 0):
        raise ValueError("expected positive geometry time constants")
    return arrays


def _views(state):
    import warp as wp

    result = {key: wp.to_torch(getattr(state, key)) for key in COUNTS}
    result.update({f"efc_{key}": wp.to_torch(getattr(state.efc, key)) for key in ROWS})
    result.update({f"contact_{key}": wp.to_torch(getattr(state.contact, key)) for key in CONTACT})
    return result


def allocate(bindings, state=None, *, njmax=1500, njmax_nnz=39028):
    """Borrow Mjlab arrays for live graphs. Isolated probes allocate the same strides."""
    data = bindings.data
    worlds = len(data["qvel"])
    contact_count = worlds * CAPACITY

    def integer(*dims):
        return data["qvel"].new_empty(dims, dtype=torch.int32)

    if state is not None:
        if state.nworld != worlds or state.naconmax != contact_count:
            raise ValueError("constraint world count or contact capacity mismatch")
        data.update(_views(state))
    else:
        for name in COUNTS:
            data[name] = integer(worlds)
        for name in ROWS:
            shape = (worlds, njmax)
            if name in ("J", "J_colind"):
                shape = (worlds, 1, njmax_nnz)
            if name == "D":
                shape = (worlds, ((njmax + 15) // 16) * 16)
            dtype = torch.int32 if name in ("type", "id", "J_rownnz", "J_rowadr", "J_colind") else torch.float32
            data[f"efc_{name}"] = data["qvel"].new_empty(shape, dtype=dtype)
        data["contact_efc_address"] = integer(contact_count, 4)
        for name, width in (("friction", 5), ("solref", 2), ("solimp", 5)):
            data[f"contact_{name}"] = data["qvel"].new_empty((contact_count, width))
    data["efc_nnz"] = integer(worlds)


def capture_rows(path, state, tick):
    """Record live rows only. Contact parameters are saved by capture_pairs."""
    counts = {key: getattr(state, key).numpy().astype(np.int64) for key in COUNTS}
    for key, value in counts.items():
        np.save(path / f"d{tick}_{key}.npy", value.astype(np.int32))
    active = counts["nefc"]
    if np.any(active < 0) or np.any(active > state.njmax):
        raise ValueError("constraint capacity exceeded")
    prefix = counts["nf"] + counts["nl"]
    width = state.efc.J_rownnz.numpy()
    mask = np.arange(state.njmax)[None, :] < active[:, None]
    nnz = np.where(mask, width, 0).sum(axis=1)
    if np.any(nnz < 0) or np.any(nnz > state.njmax_nnz):
        raise ValueError("constraint Jacobian capacity exceeded")
    addresses = state.efc.J_rowadr.numpy().astype(np.int64)
    if np.any(mask & ((addresses < 0) | (addresses + width > nnz[:, None]))):
        raise ValueError("constraint rows exceed packed Jacobian extent")
    np.save(path / f"d{tick}_efc_nnz.npy", nnz.astype(np.int32))
    for key in ROWS + ["force", "state"]:
        value = getattr(state.efc, key).numpy()
        end = nnz if key in ("J", "J_colind") else active
        valid = np.arange(value.shape[-1])[None, :] < end[:, None]
        if key == "Jqvel":
            valid &= np.arange(value.shape[-1])[None, :] >= prefix[:, None]
        np.save(path / f"d{tick}_efc_{key}.npy", np.where(valid.reshape(value.shape), value, 0))
