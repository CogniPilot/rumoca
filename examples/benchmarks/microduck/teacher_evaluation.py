# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Score a frozen policy under the teacher's rough-terrain commands and resets."""

import hashlib
import json
from contextlib import contextmanager
from unittest.mock import patch

import numpy as np
import torch


def score(command, velocity, contacts, done, dt):
    """Ignore all state following each world's first reset, including the reset pose."""
    if (command.ndim != 3 or command.shape[-1] != 3 or command.shape != velocity.shape
            or done.shape != command.shape[:2] or contacts.shape != (*done.shape, 2)
            or not np.isfinite(command).all() or not np.isfinite(velocity).all()
            or not 0 < dt < 1):
        raise ValueError("Invalid walking trajectory")
    valid = ~np.logical_or.accumulate(done, axis=0)
    if not valid.any():
        raise ValueError("No pre-reset samples")
    # Count a transfer only when single support changes feet. Intermediate
    # flight and double support do not generate additional steps.
    support = contacts[..., 0].astype(int) - contacts[..., 1].astype(int)
    previous = np.zeros(done.shape[1], dtype=int)
    transfers = np.zeros_like(previous)
    for side, active in zip(support, valid, strict=True):
        transfers += active & (previous * side < 0)
        previous = np.where(side != 0, side, previous)
    xy = command[..., :2]
    speed = np.linalg.norm(xy, axis=2)
    moving = valid & (speed >= 0.1)
    measured = velocity[..., :2]
    along = (measured * xy).sum(axis=2)[moving] / speed[moving]
    error = velocity[valid] - command[valid]
    return dict(survivors=int(valid[-1].sum()), worlds=len(previous),
                seconds=float(dt * len(valid)), valid_samples=int(valid.sum()),
                mean_uninterrupted_s=float(dt * valid.sum(axis=0).mean()),
                xy_rmse_m_s=float(np.sqrt((error[:, :2]**2).sum(axis=1).mean())),
                yaw_rate_rmse_rad_s=float(np.sqrt((error[:, 2]**2).mean())),
                moving_samples=int(moving.sum()),
                commanded_m_s=float(speed[moving].mean()) if moving.any() else None,
                along_command_m_s=float(along.mean()) if moving.any() else None,
                median_support_transfers=float(np.median(transfers)),
                survivors_with_two_transfers=int(((transfers >= 2) & valid[-1]).sum()))


def digest(value):
    return hashlib.sha256(value.detach().cpu().contiguous().numpy().tobytes()).hexdigest()


@contextmanager
def command_profile(manager, straight):
    """Keep Pollen's reset and sampling sequence, including mid-episode resampling."""
    if not straight:
        yield
        return
    original = manager.compute

    def compute(dt):
        original(dt=dt)
        manager.get_command("twist").zero_()[:, 0].fill_(.25)
        manager.get_command("head_pose").zero_()
        manager.get_command("body_pose").zero_()
        manager.get_term("twist").is_standing_env.zero_()

    with patch.object(manager, "compute", compute):
        yield


class Evaluation:
    """Both backends execute the same frozen, deterministic RSL-RL actor."""

    def __init__(self, runner):
        self.vec = runner.env
        self.base = self.vec.unwrapped
        self.actor = runner.get_inference_policy()
        self.obs = self.vec.get_observations()
        self.initial = dict(actor_obs=digest(self.obs["actor"]))
        self.plant = self.failure = None
        self.steps = 0
        self.rows = []

    def step(self):
        command = self.base.command_manager.get_command("twist").clone()
        action = self.actor(self.obs, stochastic_output=False)
        if not self.steps:
            self.initial.update(action=digest(action), command=digest(command))
        self.obs, _, done, _ = self.vec.step(action)
        robot = self.base.scene["robot"].data
        velocity = torch.cat((robot.root_link_lin_vel_b[:, :2], robot.root_link_ang_vel_b[:, 2:]), 1)
        feet = self.base.scene["feet_ground_contact"].data.found
        support = (feet.reshape(len(done), 2) > 0)
        self.rows.append((command, velocity, support, done.reshape(-1).bool().clone()))
        self.steps += 1

    def dispatch(self, ptr, payload):
        try:
            if json.loads(payload) != dict(event="evaluate", index=self.steps):
                raise ValueError("Unexpected frozen policy callback")
            self.plant.handle = ptr
            self.step()
            return 0
        except BaseException as error:
            self.failure = error
            return -1
        finally:
            self.plant.handle = None

    def close(self):
        self.plant = None


@torch.inference_mode()
def evaluate(args, runner):
    with command_profile(runner.env.unwrapped.command_manager, args.straight_walk):
        evaluate_policy(args, runner)


def evaluate_policy(args, runner):
    from train import execute, library
    from teacher_plant import Velocity2Plant

    checkpoint = torch.load(args.evaluate, map_location="cpu", weights_only=True)
    runner.alg.actor.load_state_dict(checkpoint["actor_state_dict"], strict=True)
    saved_step = checkpoint["infos"]["env_state"]["common_step_counter"]
    start = args.curriculum_step if args.curriculum_step is not None else saved_step
    runner.env.unwrapped.common_step_counter = start
    # Terrain generation changes the number of boxes and hence the robot's
    # geometry IDs. Keep the release scene and vary only episode resets.
    runner.env.unwrapped.reset(seed=args.seed + 1)
    if runner.env.unwrapped.common_step_counter != start:
        raise RuntimeError("Unexpected curriculum step after reset")
    run = Evaluation(runner)
    if args.straight_walk:
        requested = torch.zeros_like(run.obs["actor"][:, 48:61])
        requested[:, 0] = .25
        torch.testing.assert_close(run.obs["actor"][:, 48:61], requested, rtol=0, atol=0)
    if args.evaluation_plant:
        bridge, build = args.evaluation_plant
        run.lib = library(bridge)
        run.plant = Velocity2Plant(run.base.sim, run.lib.rumoca_pollen_tick)
        options = dict(evaluation=run.plant.bindings.request(build), worlds=args.worlds,
                       decisions=args.evaluation_steps)
        execute(run, options, native_physics=True)
    else:
        for _ in range(args.evaluation_steps):
            run.step()
    if run.steps != args.evaluation_steps:
        raise RuntimeError("Incomplete frozen evaluation")
    arrays = [torch.stack(rows).cpu().numpy() for rows in zip(*run.rows, strict=True)]
    if args.straight_walk and not np.all(arrays[0] == [.25, 0., 0.]):
        raise ValueError("The forward command changed during evaluation")
    result = score(*arrays, run.base.step_dt)
    if args.curriculum_step is not None:
        result.update(checkpoint_step=saved_step, curriculum_step=start)
    result.update(initial_sha256=run.initial, checkpoint_sha256=hashlib.sha256(
        args.evaluate.read_bytes()).hexdigest(), iteration=checkpoint["iter"])
    text = json.dumps(result, indent=2, allow_nan=False)
    (args.output / "evaluation.json").write_text(text + "\n")
    print(text, flush=True)
