"""Compare active sparse rows by physical identity, independent of append order."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

import numpy as np
import torch

import backlash_broadphase as broadphase
import backlash_constraint as constraint
import backlash_newton as newton

CONTACTS = "worldid geom geomcollisionid dist pos frame".split()
SOLVER = ("qacc", "Ma", "qfrc_constraint", "solver_niter", "efc_state", "efc_force")


def _row_keys():
    return [*constraint.COUNTS, "efc_nnz", *(f"efc_{k}" for k in constraint.ROWS)]


def _contact_keys():
    return [f"contact_{k}" for k in CONTACTS + list(constraint.CONTACT)]


def _load(path, tick, names):
    return {k: np.load(path / f"d{tick}_{k}.npy", allow_pickle=False) for k in names}


def _install_contacts(bindings, expected):
    """Make each reference contact its own candidate for a rows-only probe."""
    broadphase.allocate(bindings, contacts=True)
    data = bindings.data
    count = len(expected["contact_geom"])
    if count > len(data["contact"]):
        raise ValueError("reference contacts exceed active queue")
    data["ncollision"].fill_(count)
    data["nacon"].fill_(count)
    data["candidate_index"][:count].copy_(torch.arange(count, dtype=torch.int32))
    data["collision_worldid"][:count].copy_(torch.from_numpy(expected["contact_worldid"]))
    data["collision_pair"][:count].copy_(torch.from_numpy(expected["contact_geom"]))
    points = np.column_stack((expected["contact_dist"], expected["contact_pos"],
                              expected["contact_geomcollisionid"].astype(np.float32),
                              expected["contact_frame"].reshape(count, 9)))
    data["contact"][:count].copy_(torch.from_numpy(points))


def prepare_sensors(path, tick, groups, bindings):
    """Read reference forces only when the native solve is not under test."""
    data = bindings.data
    if "constraint" not in groups:
        contacts = _load(path, tick, _contact_keys())
        _install_contacts(bindings, contacts)
        if "newton" not in groups:
            constraint.allocate(bindings)
        for key in ("contact_friction", "contact_efc_address"):
            shape = (len(data["contact"]), contacts[key].shape[1])
            if key not in data:
                data[key] = torch.empty(shape, dtype=torch.from_numpy(contacts[key]).dtype,
                                        device=data["qvel"].device)
            data[key][:len(contacts[key])].copy_(torch.from_numpy(contacts[key]))
    if "newton" not in groups:
        force = _load(path, tick, ["efc_force"])["efc_force"]
        data["efc_force"] = torch.from_numpy(force).to(data["qvel"].device)
    data["sensordata"] = data["qvel"].new_full((len(data["qvel"]), 28), float("nan"))
    return _load(path, tick, ["sensordata"])["sensordata"]


def prepare(path, tick, groups, bindings):
    rows = _load(path, tick, _row_keys())
    data = bindings.data
    if "constraint" in groups:
        rows.update(_load(path, tick, _contact_keys()))
        if "broadphase" not in groups:
            _install_contacts(bindings, rows)
        constraint.allocate(bindings, njmax_nnz=rows["efc_J"].shape[-1])
        for key in _row_keys() + [f"contact_{k}" for k in constraint.CONTACT]:
            data[key].fill_(float("nan") if data[key].is_floating_point() else -1)
    else:
        for key, values in rows.items():
            data[key] = torch.from_numpy(values).to(data["qvel"].device)
    if "newton" in groups:
        rows.update(_load(path, tick, SOLVER))
        newton.allocate(bindings)
        for key in SOLVER:
            data[key].fill_(float("nan") if data[key].is_floating_point() else -1)
    return rows


def _same(name, actual, expected):
    if not np.array_equal(actual, expected):
        raise ValueError(f"mismatched {name} in sparse constraints")


def _contact_permutation(data, rows):
    n = int(data["nacon"].item())
    _same("contact count", n, len(rows["contact_worldid"]))
    slot = data["candidate_index"][:n].cpu().numpy()
    if np.any(slot < 0) or np.any(slot >= int(data["ncollision"].item())):
        raise ValueError("invalid source pair in constraint probe")
    got = np.column_stack((data["collision_worldid"].cpu().numpy()[slot],
                           data["collision_pair"].cpu().numpy()[slot],
                           data["contact"][:n, 4].cpu().numpy().astype(np.int32)))
    wanted = np.column_stack((rows["contact_worldid"], rows["contact_geom"],
                              rows["contact_geomcollisionid"]))
    native = np.lexsort(got[:, ::-1].T)
    stock = np.lexsort(wanted[:, ::-1].T)
    _same("contact keys", got[native], wanted[stock])
    if np.any(np.all(np.diff(wanted[stock], axis=0) == 0, axis=1)):
        raise ValueError("ambiguous reference contact identity")
    return native[np.argsort(stock)]


def _permutation(w, rows, actual, mapping):
    n = int(rows["nefc"][w])
    stop = int(rows["nf"][w] + rows["nl"][w])
    ids = rows["efc_id"][w, :stop]
    types = rows["efc_type"][w, :stop]
    native = np.lexsort((actual["efc_id"][w, :stop], actual["efc_type"][w, :stop]))
    idx = np.full(n, -1, dtype=np.int64)
    idx[np.lexsort((ids, types))] = native
    for i in np.flatnonzero(rows["contact_worldid"] == w):
        j = mapping[i]
        source = actual["contact_efc_address"][j]
        target = rows["contact_efc_address"][i]
        if min(source.min(), target.min()) < stop or max(source.max(), target.max()) >= n:
            raise ValueError("invalid pyramid row address")
        if np.any(actual["efc_id"][w, source] != j) or np.any(rows["efc_id"][w, target] != i):
            raise ValueError("broken row-to-contact mapping")
        idx[target] = source
    _same("row coverage", np.sort(idx), np.arange(n))
    _same("joint identities", actual["efc_id"][w, idx[:stop]], ids)
    _same("constraint type", actual["efc_type"][w, idx], rows["efc_type"][w, :n])
    return idx


def _columns(fields, w, order):
    widths = fields["efc_J_rownnz"][w, order]
    addresses = fields["efc_J_rowadr"][w, order]
    if np.any(widths < 0) or np.any(widths > 34):
        raise ValueError("invalid sparse row length")
    total = fields["efc_nnz"][w]
    columns = np.repeat(addresses + widths - widths.cumsum(), widths) + np.arange(widths.sum())
    _same("packed Jacobian coverage", np.sort(columns), np.arange(total))
    return columns


def fields(data, rows, groups):
    """Reorder row-wise data only for comparison. Native Newton sees native order."""
    mixed = "constraint" in groups
    solve = "newton" in groups
    actual = {k: data[k].cpu().numpy() for k in _row_keys()}
    if mixed:
        mapping = _contact_permutation(data, rows)
        for key in constraint.CONTACT:
            name = "contact_" + key
            actual[name] = data[name].cpu().numpy()
            if key != "efc_address":
                yield name, actual[name][mapping], rows[name]
        for key in (*constraint.COUNTS, "efc_nnz"):
            _same(key, actual[key], rows[key])
    if solve:
        for key in SOLVER:
            actual[key] = data[key].cpu().numpy()
            if not key.startswith("efc_"):
                yield key, actual[key].astype(np.float32), rows[key].astype(np.float32)
    ordered = []
    for w, n in enumerate(rows["nefc"]):
        ref = np.arange(n)
        idx = _permutation(w, rows, actual, mapping) if mixed else ref
        ordered.append((w, idx, ref))
    names = "efc_pos efc_margin efc_D efc_vel efc_aref efc_frictionloss efc_Jqvel".split() if mixed else []
    if solve:
        names += ["efc_state", "efc_force"]
    for name in names:
        got, want = [], []
        for w, idx, ref in ordered:
            start = int(rows["nf"][w] + rows["nl"][w]) if name == "efc_Jqvel" else 0
            got.append(actual[name][w, idx[start:]])
            want.append(rows[name][w, ref[start:]])
        yield name, np.concatenate(got).astype(np.float32), np.concatenate(want).astype(np.float32)
    if mixed:
        values, expected = [], []
        for w, idx, ref in ordered:
            _same("row widths", actual["efc_J_rownnz"][w, idx], rows["efc_J_rownnz"][w, ref])
            a, b = _columns(actual, w, idx), _columns(rows, w, ref)
            _same("column indices", actual["efc_J_colind"][w, 0, a], rows["efc_J_colind"][w, 0, b])
            values.append(actual["efc_J"][w, 0, a])
            expected.append(rows["efc_J"][w, 0, b])
        yield "efc_J", np.concatenate(values), np.concatenate(expected)
