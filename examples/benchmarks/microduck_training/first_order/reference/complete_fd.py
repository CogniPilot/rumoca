# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.


"""Independent CPU finite differences of the complete one-step objective."""

from types import SimpleNamespace

import jax
import numpy as np

import fixture
from walking import Walking


class Objective(Walking):
    """Reuse the task observation and reward without initializing a CUDA step."""

    def __init__(self, q0):
        self.command = np.array(fixture.COMMAND)
        self.q0 = np.asarray(q0, dtype=np.float32).astype(float)

    def project(self, x, y, seed):
        before = SimpleNamespace(qpos=x["qpos"], qvel=x["qvel"], aux=dict(previous=x["previous"]))
        after = SimpleNamespace(qpos=y["qpos"], qvel=y["qvel"])
        reward, _ = self.reward(after, x["action"], before)
        values = dict(**y, previous=x["action"], obs=self.obs(before), reward=reward)
        if values.keys() != seed.keys():
            raise ValueError("projection does not cover every task output")
        return sum((v * seed[k]).reshape(len(v), -1).sum(axis=1) for k, v in values.items())


def directions(groups, q, vjp):
    for name, (field, indices) in groups.items():
        if name == "tangent":
            # Perturb along a local orthonormal basis of the unit sphere in R^4.
            basis, _ = np.linalg.qr(q[3:7, None], mode="complete")
            for axis in basis.T[1:]:
                yield field, slice(3, 7), axis, vjp[field][3:7] @ axis
        else:
            for i in indices:
                yield field, i, 1., vjp[field][i]


def sample(model, substeps, base, field, idx, change):
    x = base.copy()
    x[field] = base[field].copy()
    x[field][idx] += change
    if field == "raw":
        # Center the smooth difference at the recorded rounded action and control.
        delta = np.tanh(x[field]) - np.tanh(base[field])
        x["action"] = base["action"] + delta
        x["ctrl"] = base["ctrl"] + .5 * delta
    args = {k: x[k] for k in ("qpos", "qvel", "warm", "act", "ctrl")}
    y = model.step(**args, substeps=substeps)
    return x, dict(zip(("qpos", "qvel", "warm", "act"), y, strict=True))


def rows(frame, lane):
    def select(d):
        return {k: np.array(v[lane], float) for k, v in d.items()}

    state = select(frame["state"])
    state.update(select({k: frame[k] for k in ("raw", "action", "ctrl")}))
    seed = select(frame["seed"])
    if np.any(seed["warm"]):
        raise ValueError("solver warm start must carry zero adjoint")
    return state, seed, select(frame["vjp"])


def projections(model, substeps, frames, groups, q0):
    groups["previous"] = ("previous", list(range(fixture.NU)))
    groups["tangent"] = ("qpos", list(range(3)))
    probes, gradient = [], []
    for frame in frames:
        for i in range(len(frame["raw"])):
            state, seed, adjoint = rows(frame, i)
            row = []
            for field, idx, axis, dot in directions(groups, state["qpos"], adjoint):
                row.append(dot)
                for h in (1e-6, -1e-6, 2.5e-7, -2.5e-7):
                    x, y = sample(model, substeps, state, field, idx, h * axis)
                    probes.append((x, y, seed))
            gradient.append(row)

    def stack(items):
        return {key: np.stack([r[key] for r in items]) for key in items[0]}

    gradient = np.asarray(gradient)
    values = jax.jit(Objective(q0).project)(*map(stack, zip(*probes, strict=True)))
    v = np.asarray(values).reshape(*gradient.shape, 4)
    splits = np.cumsum([len(ids) for _, ids in groups.values()])[:-1]

    def partition(a):
        return dict(zip(groups, np.split(a, splits, axis=1), strict=True))

    return partition(gradient), partition((v[..., 0] - v[..., 1]) / 2e-6), partition((v[..., 2] - v[..., 3]) / 5e-7)
