# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Compare the point and frame for each contact independently of queue order."""

import numpy as np

from backlash_broadphase import CAPACITY, GEOMS, TERRAIN


NARROW = ("box-mesh", "heightfield")


def ordered(keys, witnesses, worlds):
    """The reference assigns a point ID before filtering inactive witnesses."""
    if (keys.dtype != np.int32 or keys.ndim != 2 or keys.shape[1] != 4
            or witnesses.shape != (len(keys), 13) or len(keys) > worlds*CAPACITY
            or np.any(keys < 0) or np.any(keys[:, 0] >= worlds)
            or np.any(keys[:, 1] >= keys[:, 2]) or np.any(keys[:, 2] < TERRAIN)
            or np.any(keys[:, 2] >= GEOMS) or np.any(keys[:, 3] >= 4)):
        raise ValueError("Invalid contact queue")
    if (witnesses.dtype != np.float32 or not np.isfinite(witnesses).all()
            or np.any(witnesses[:, 0] >= 0)):
        raise ValueError("Invalid active zero-margin witness")
    order = np.lexsort(keys[:, ::-1].T)
    sorted_keys = keys[order]
    if np.any(np.all(sorted_keys[1:] == sorted_keys[:-1], axis=1)):
        raise ValueError("Duplicate contact ID for a pair")
    return sorted_keys, witnesses[order]


def actual_contacts(data):
    worlds = len(data["geom_xpos"])
    n = int(data["nacon"].item())
    if not 0 <= n <= worlds*CAPACITY:
        raise ValueError("Invalid contact count")
    pair = data["candidate_index"][:n].cpu().numpy()
    if np.any(pair < 0) or np.any(pair >= int(data["ncollision"].item())):
        raise ValueError("Invalid collision source for contact")
    values = data["contact"][:n].cpu().numpy()
    point = values[:, 4]
    if not np.isin(point, [0, 1, 2, 3]).all():
        raise ValueError("Invalid manifold point ID")
    keys = np.column_stack([data["collision_worldid"].cpu().numpy()[pair],
                            data["collision_pair"].cpu().numpy()[pair], point.astype(np.int32)])
    return ordered(keys, np.delete(values, 4, axis=1), worlds)


def reference_contacts(path, tick, stages, types, worlds):
    def get(name):
        return np.load(path / f"d{tick}_contact_{name}.npy", allow_pickle=False)

    keys = np.column_stack((get("worldid"), get("geom"), get("geomcollisionid")))
    witnesses = np.column_stack((get("dist"), get("pos"), get("frame").reshape(-1, 9)))
    keys, witnesses = ordered(keys, witnesses, worlds)
    heightfield = types[keys[:, 1]] == 1
    included = np.where(heightfield, "heightfield" in stages, "box-mesh" in stages)
    return keys[included], witnesses[included]


def witness_fields(path, tick, selection, bindings):
    kinds = bindings.model["geom_type"].cpu().numpy()
    expected, target = reference_contacts(
        path, tick, selection, kinds, len(bindings.data["geom_xpos"]))
    ids, actual = actual_contacts(bindings.data)
    if not np.array_equal(ids, expected):
        missing = set(map(tuple, expected.tolist())) - set(map(tuple, ids.tolist()))
        extra = set(map(tuple, ids.tolist())) - set(map(tuple, expected.tolist()))
        raise ValueError(f"Contact IDs at tick {tick}, missing {sorted(missing)[:3]}, "
                         f"unexpected {sorted(extra)[:3]}")
    for key, cols in (("dist", slice(0, 1)), ("pos", slice(1, 4)), ("frame", slice(4, 13))):
        yield "contact_" + key, actual[:, cols], target[:, cols]
