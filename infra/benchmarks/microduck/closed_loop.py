# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Evaluate the frozen Pollen actor, changing only who advances the mechanics.

The controller, its observation delays and the BAM motor are upstream code.
No optimizer, resets, command resampling or interval disturbances are run.
Host copies are intentional for this untimed diagnostic.
"""

import argparse
from hashlib import sha256
import json
from pathlib import Path
import subprocess
import sys

import numpy as np
import torch
from mjlab.utils.lab_api.math import quat_apply
from pollen_scene import RANDOMIZED, Snapshot, initial, initialize


def restore_dry(env, dry):
    # BAM strips each dry-friction reaction from gearbox load on the next tick.
    servo, = env.scene["robot"].actuators
    efc = env.sim.wp_data.efc
    ids = servo._as_tensor(efc.id)[:, :15].long() - 6
    servo._as_tensor(efc.force)[:, :15].copy_(dry.gather(1, ids))


def pair_initial(env, path):
    # Seed the reference with the same realized, randomized inertias. Even two
    # stock starts can differ in their GPU reductions at the same RNG seed.
    servo, = env.scene["robot"].actuators
    def array(key):
        return torch.tensor(np.fromfile(path / f"{key}.bin", "<f4"), device=env.device)
    for model, keys in (
        (env.sim.wp_model, RANDOMIZED),
        (env.sim.wp_data, ("qfrc_bias", "qfrc_actuator", "qfrc_constraint")),
    ):
        for field in keys:
            destination = servo._as_tensor(getattr(model, field))
            destination.copy_(array(field).reshape_as(destination))
    restore_dry(env, array("dry").view(env.num_envs, 15))


class Native:
    def __init__(self, args, scene):
        self.worlds = args.worlds
        self.tick = 0
        self.process = subprocess.Popen([
            str(args.executable), "--worlds", str(args.worlds), "pollen", str(args.physics),
            str(scene), "drive", "--steps", str(args.steps),
        ], stdin=subprocess.PIPE, stdout=subprocess.PIPE)

        while line := self.process.stdout.readline(4096):
            if line == f"rumoca-pollen-1 {self.worlds} 233\n".encode():
                return
            if not line.startswith(b"CUDA "):
                raise RuntimeError(f"Unexpected runner message {line!r}")
        raise RuntimeError("Runner failed to initialize")

    def advance(self, env, refresh):
        data, model = env.sim.data, env.sim.wp_model
        p, n = self.process, self.worlds
        for array in (env.sim.wp_data.ctrl, model.dof_frictionloss, model.dof_damping):
            p.stdin.write(array.numpy().astype("<f4", copy=False).tobytes())
        p.stdin.flush()
        raw = p.stdout.read(n * 233 * 4)
        if len(raw) != n * 233 * 4:
            raise RuntimeError(f"Incomplete physics response ({len(raw)} bytes, status {p.poll()})")
        state = np.frombuffer(raw, dtype="<f4")
        self.tick += 1
        if not np.isfinite(state[:n*121]).all():
            raise ValueError(f"Nonfinite physics at tick {self.tick}, fields {np.flatnonzero(~np.isfinite(state[:n*121]))[:20]}")
        fields = np.split(state, np.array([22, 43, 85, 121]) * n)
        q, v, forces, reaction = (torch.tensor(a.reshape(n, -1), device=env.device) for a in fields[:4])
        data.qpos.copy_(q)
        data.qvel.copy_(v)
        data.qfrc_bias.copy_(forces[:, :21])
        data.qfrc_actuator.copy_(forces[:, 21:])
        data.qfrc_constraint.copy_(reaction[:, :21])
        restore_dry(env, reaction[:, 21:])
        if refresh:
            # The actor reads the free body's orientation and angular velocity.
            # Free-joint qvel is in body coordinates, cvel is in world coordinates.
            root = env.scene["robot"].data.indexing.root_body_id
            data.xpos[:, root] = q[:, :3]
            data.xquat[:, root] = q[:, 3:7]
            data.cvel[:, root, :3] = quat_apply(q[:, 3:7], v[:, 3:6])
        return (fields[4].reshape(n, 2, 4, 14)[:, :, :, 4] >= 0).any(axis=-1)

    def close(self):
        self.process.stdin.close()
        self.process.stdout.close()
        if self.process.wait(timeout=15) and not sys.exc_info()[0]:
            raise RuntimeError(f"Native runner exited with status {self.process.returncode}")


class Reference:
    @staticmethod
    def advance(env, refresh):
        env.sim.step()
        d = env.sim.wp_data
        count = int(d.nacon.numpy()[0])
        if count > d.naconmax:
            raise ValueError("Reference contact overflow")
        geom = d.contact.geom.numpy()[:count]
        world = d.contact.worldid.numpy()[:count]
        pairs = env.sim.wp_model.nxn_geom_pair_filtered.numpy().reshape(-1, 2)
        feet = pairs[pairs[:, 0] == 0, 1]
        hit = np.zeros((env.num_envs, 2), dtype=bool)
        for i, foot in enumerate(feet):
            hit[world[(geom[:, 0] == 0) & (geom[:, 1] == foot)], i] = True
        if refresh:
            env.sim.forward()
        return hit

    @staticmethod
    def close():
        pass


def report(q, hit, dt):
    # Pollen's fell_over limit is 70 degrees from vertical.
    if not np.isfinite(q).all() or len(q) != len(hit)+1:
        raise ValueError("Invalid pose stream")
    w, x, y, z = q[:, :, 3:7].transpose(2, 0, 1)
    upright = (1 - 2*(x*x + y*y) >= np.cos(np.deg2rad(70))).all(axis=0)
    heading = np.unwrap(np.arctan2(2*(w*z+x*y), 1-2*(y**2+z**2)), axis=0)
    yaw = heading[0]
    turn = np.rad2deg(heading[-1] - yaw)
    step = np.diff(q[:, :, :2], axis=0)
    along = (step[:, :, 0]*np.cos(heading[:-1]) + step[:, :, 1]*np.sin(heading[:-1])).sum(axis=0)
    delta = q[-1, :, :2] - q[0, :, :2]
    forward = delta[:, 0]*np.cos(yaw) + delta[:, 1]*np.sin(yaw)
    # Count exchanges of single support. Ignore flight and double support.
    switches = []
    for feet in hit.transpose(1, 0, 2):
        single = feet[feet.sum(axis=1) == 1, 0]
        switches.append(int(np.count_nonzero(single[1:] != single[:-1])))
    return dict(worlds=len(forward), seconds=dt*len(hit), upright=int(upright.sum()),
                median_forward_m=float(np.median(forward)),
                median_body_speed_mps=float(np.median(along))/(dt*len(hit)),
                median_abs_turn_deg=float(np.median(abs(turn))),
                median_support_switches=float(np.median(switches)),
                per_world_forward_m=forward.tolist(), per_world_switches=switches,
                per_world_upright=upright.tolist())


def drive(args, env, actor, obs, engine, directory):
    expected = torch.tensor([args.speed, 0., 0.], device=env.device)
    poses = [env.sim.data.qpos.cpu().numpy().copy()]
    hit, actions, observations = [], [], []
    for _ in range(args.steps):
        torch.testing.assert_close(env.command_manager.get_command("twist"), expected.expand(args.worlds, 3))
        observations.append(obs["actor"].cpu().numpy().copy())
        action = actor(obs)
        actions.append(action.cpu().numpy().copy())
        env.action_manager.process_action(action)
        for tick in range(4):
            env._sim_step_counter += 1
            env.action_manager.apply_action()
            env.scene.write_data_to_sim()
            hit.append(engine.advance(env, tick == 3))
            env.scene.update(dt=env.physics_dt)
            poses.append(env.sim.data.qpos.cpu().numpy().copy())
        obs["actor"] = env.observation_manager.compute_group("actor", update_history=True)
        # These are the actual actor inputs, including the noisy delayed channels.
        if not torch.isfinite(obs["actor"]).all():
            raise ValueError("Nonfinite actor observation")
    poses, hit = np.stack(poses), np.stack(hit)
    np.savez(directory / "trajectory.npz", qpos=poses, contacts=hit,
             actions=np.stack(actions), actor=np.stack(observations))
    poses.astype("<f4", copy=False).tofile(directory / "qpos.bin")
    return report(poses, hit, env.physics_dt)


@torch.inference_mode()
def run(args, name):
    vec, learner, obs = initialize(args.worlds, args.seed, args.speed)
    directory = args.output / name
    try:
        scene = directory / "initial"
        if name == "warp":
            pair_initial(vec.unwrapped, args.output / "rumoca" / "initial")
        save = Snapshot(scene)
        servo, = vec.unwrapped.scene["robot"].actuators
        ids = servo._as_tensor(vec.unwrapped.sim.wp_data.efc.id)[:, :15]
        if not torch.all(ids.sort(dim=1).values == torch.arange(6, 21, device=vec.device)):
            raise ValueError("Expected 15 leading motor friction constraints")
        initial(save, vec.unwrapped, learner, obs)
        save.finish(seed=args.seed, worlds=args.worlds)
        model = torch.load(args.checkpoint, map_location=vec.device, weights_only=True)
        learner.actor.load_state_dict(model["actor_state_dict"], strict=True)
        learner.actor.eval()
        torch.cuda.manual_seed(args.seed)
        engine = Native(args, scene) if name == "rumoca" else Reference()
        try:
            result = drive(args, vec.unwrapped, learner.actor, obs, engine, directory)
        finally:
            engine.close()
        print(name, json.dumps(result), flush=True)
        (directory / "metrics.json").write_text(json.dumps(result, indent=2) + "\n")
        return {**save.fields, "final_rng": sha256(torch.cuda.get_rng_state().numpy().tobytes()).hexdigest()}
    finally:
        vec.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("executable", "physics", "checkpoint", "output"):
        parser.add_argument(key, type=Path)
    parser.add_argument("--worlds", type=int, default=16)
    parser.add_argument("--steps", type=int, default=250)
    parser.add_argument("--seed", type=int, default=42)
    parser.add_argument("--speed", type=float, default=0.25)
    args = parser.parse_args()
    if not 1 <= args.worlds <= 8192 or not 1 <= args.steps <= 1000:
        parser.error("Expected 1..8192 worlds and 1..1000 control steps")
    if not np.isfinite(args.speed) or abs(args.speed) > 0.4:
        parser.error("Expected a speed in Pollen's [-0.4, 0.4] m/s range")
    args.output.mkdir(parents=True)
    (args.output / "run.json").write_text(json.dumps(dict(
        **vars(args), checkpoint_sha256=sha256(args.checkpoint.read_bytes()).hexdigest()
    ), default=str, indent=2) + "\n")
    left = run(args, "rumoca")
    right = run(args, "warp")
    differences = sorted(k for k in left.keys() | right.keys() if left.get(k) != right.get(k))
    with np.load(args.output / "rumoca/trajectory.npz") as a, np.load(args.output / "warp/trajectory.npz") as b:
        if not np.array_equal(a["actions"][0], b["actions"][0]):
            differences.append("first_action")
    if differences:
        raise ValueError(f"Unpaired startup fields {differences}")
    (args.output / "paired.json").write_text(json.dumps(left, indent=2) + "\n")


if __name__ == "__main__":
    main()
