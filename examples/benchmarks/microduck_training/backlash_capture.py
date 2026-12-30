"""Capture Warp 3.8.1 forward or step boundaries with world-local reset outputs."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

import copy
import json

import numpy as np
import torch
import warp as wp
from mujoco_warp._src import derivative, smooth
from velocity2_storage import STORAGE, reset_storage

from backlash_bindings import ADVANCED, DATA, IMPLICIT, MOVING, Bindings
from backlash_broadphase import capture_pairs, model_arrays
from backlash_constraint import capture_rows, model_arrays as constraint_arrays
from backlash_newton import capture_solution, model_arrays as newton_arrays
from pollen_reference import TASK, release_config, train


def _check_capacity(data):
    rows = data.nefc.numpy().astype(np.int64)
    collision = int(data.ncollision.numpy()[0])
    contacts = int(data.nacon.numpy()[0])
    if min(contacts, collision) < 0 or max(contacts, collision) > data.naconmax:
        raise ValueError("Pollen broadphase or narrowphase overflow")
    if rows.min() < 0 or rows.max() > data.njmax:
        raise ValueError("Pollen constraint row overflow")
    active = np.nonzero(rows)[0]
    at = (active, rows[active] - 1)
    end = data.efc.J_rowadr.numpy()[at].astype(np.int64) + data.efc.J_rownnz.numpy()[at]
    if end.size and (end.min() < 0 or end.max() > data.njmax_nnz):
        raise ValueError("Pollen sparse Jacobian overflow")
    return dict(ncollision=collision, nacon=contacts, nefc_max=int(rows.max()))


def _implicit(model, state):
    """Re-evaluate scratch that sim.step releases, without patching the stock graph.

    The still-live qM, actuator inputs and Ma were written at the step's initial
    coordinates. Supply the saved pre-writeback velocity to the derivative.
    A new factorization can have a different atomic summation order.
    """
    matrix = wp.empty_like(state.qM)
    lower = wp.empty_like(state.qLD)
    inverse = wp.empty_like(state.qLDiagInv)
    accel = wp.empty_like(state.qacc)
    derivative.deriv_smooth_vel(model, state, matrix)
    smooth.factor_solve_i(model, state, matrix, lower, inverse, accel, state.efc.Ma)
    return dict(zip(IMPLICIT, (matrix, lower, inverse, accel), strict=True))


def _save_tick(path, sim, tick, step):
    state = copy.copy(sim.wp_data)
    if step:
        for key in ADVANCED:
            setattr(state, key, wp.clone(getattr(sim.wp_data, key)))
        sim.step()
    wp.synchronize_device(sim.wp_device)
    counts = _check_capacity(state)
    capture_pairs(path, sim.wp_model, state, tick)
    capture_rows(path, state, tick)
    np.save(path / f"d{tick}_sensordata.npy", state.sensordata.numpy())
    capture_solution(path, state, tick)
    for key in DATA:
        array = state.efc.Ma if key == "Ma" else getattr(state, key)
        # Read only the dynamic suffix, even with thousands of origin markers.
        value = wp.to_torch(array)
        if key in MOVING:
            value = value[:, -MOVING[key]:]
        np.save(path / f"d{tick}_{key}.npy", value.cpu().numpy())
    if step:
        for key in ADVANCED:
            np.save(path / f"after{tick}_{key}.npy", getattr(sim.wp_data, key).numpy())
        for key, value in _implicit(sim.wp_model, state).items():
            np.save(path / f"after{tick}_{key}.npy", value.numpy())
    return counts


def capture(args):
    """Keep the original graph for every observed output. No training or timing."""
    if args.worlds < 1 or args.frames < 1:
        raise ValueError("world and frame counts must be positive")
    train.configure_torch_backends()
    config = release_config(args, original=True)
    args.out.mkdir()
    with reset_storage():
        base = train.ManagerBasedRlEnv(cfg=config.env, device="cuda:0")
    env = train.RslRlVecEnvWrapper(base, clip_actions=config.agent.clip_actions)
    try:
        sim = base.sim
        actions = torch.Generator(device="cuda").manual_seed(args.seed)
        step = args.mode == "step"
        counts = []
        with wp.ScopedDevice(sim.wp_device):
            sim.forward()
            torch.cuda.synchronize()
            # Keep live ownership and check mutable fields have not been replaced.
            bindings = Bindings.from_sim(sim)
            bindings.model["actuator_acc0"] = wp.to_torch(sim.wp_model.actuator_acc0)
            bindings.model.update(model_arrays(sim.wp_model))
            bindings.model.update(constraint_arrays(sim.wp_model))
            bindings.model.update(newton_arrays(sim.wp_model))
            snapshot = {key: t.cpu() for key, t in bindings.model.items()}
            for key, value in snapshot.items():
                np.save(args.out / f"m_{key}.npy", value.numpy())
            for tick in range(args.frames):
                if not step and tick:
                    env.step(0.25 * torch.randn(args.worlds, 14, generator=actions, device="cuda"))
                torch.cuda.synchronize()
                counts.append(_save_tick(args.out, sim, tick, step))
                for key, initial in snapshot.items():
                    if not torch.equal(initial, bindings.model[key].cpu()):
                        raise ValueError(f"model field {key} changed at tick {tick}")
        summary = dict(
            task=TASK, worlds=args.worlds, frames=args.frames, mode=args.mode, reset_storage=STORAGE,
            action_seed=args.seed if not step else None, counts=counts,
        )
        (args.out / "capture.json").write_text(json.dumps(summary, indent=2) + "\n")
    finally:
        env.close()
