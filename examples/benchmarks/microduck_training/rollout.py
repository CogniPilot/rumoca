"""Write the shared MicroDuck rollout format and capture states from MJLab."""

import json
from pathlib import Path
from time import perf_counter, time_ns


class RolloutArchive:
    def __init__(self, directory: Path, layout, save_scene):
        directory.mkdir()
        self.frames = (directory / "frames.npy").open("wb")
        self.index = (directory / "index.jsonl").open("w")
        self.poses = (directory / "all-poses.npy").open("wb") if layout.get("all_pose_stride") else None
        save_scene(directory / "scene.mjb")
        path = directory / "layout.json"
        pending = path.with_suffix(".tmp")
        pending.write_text(json.dumps(layout, indent=2, allow_nan=False) + "\n")
        pending.replace(path)

    def publish(self, iteration, elapsed, total_steps, clip, poses=None):
        import numpy as np

        if (poses is None) != (self.poses is None):
            raise ValueError("The pose buffer must match the rollout layout")
        entry = {
            "offset": self.frames.tell(), "iteration": iteration, "training_elapsed_seconds": elapsed,
            "published_unix_ns": time_ns(), "frames": len(clip), "total_steps": total_steps,
        }
        np.save(self.frames, clip, allow_pickle=False)
        self.frames.flush()
        if self.poses is not None:
            entry["all_pose_offset"] = self.poses.tell()
            np.save(self.poses, poses, allow_pickle=False)
            self.poses.flush()
        self.index.write(json.dumps(entry, allow_nan=False) + "\n")
        self.index.flush()

    def close(self):
        self.frames.close()
        self.index.close()
        if self.poses is not None:
            self.poses.close()


class MJLabRolloutCapture:
    def __init__(self, env, directory: Path, world_count, all_poses, *, backend="mujoco-warp"):
        import mujoco

        self.sim = env.unwrapped.sim
        self.environments = env.num_envs
        self.count = min(world_count, self.environments)
        self.all_pose_stride = 4 if all_poses else None
        self.pending = []
        self.pending_poses = []
        self.total_steps = 0
        self.capture_seconds = 0.0
        model = self.sim.mj_model
        layout = {
            "backend": backend,
            "environments": self.environments,
            "worlds": list(range(self.count)),
            "all_pose_stride": self.all_pose_stride,
            "seconds_per_frame": float(env.unwrapped.step_dt),
            "positions": int(model.nq),
            "velocities": int(model.nv),
            "action_width": int(env.num_actions),
            "columns": ["qpos", "qvel", "policy_action", "reward", "done"],
        }
        self.archive = RolloutArchive(
            directory, layout, lambda path: mujoco.mj_saveModel(model, str(path), None)
        )

    def record(self, actions, rewards, dones):
        import torch

        start = perf_counter()
        positions = self.sim.data.qpos
        if self.all_pose_stride and len(self.pending) % self.all_pose_stride == 0:
            self.pending_poses.append(positions.to(dtype=torch.float32, copy=True))
        velocities = self.sim.data.qvel[:self.count]
        self.pending.append(torch.cat((
            positions[:self.count], velocities, actions[:self.count],
            rewards[:self.count].reshape(-1, 1), dones[:self.count].reshape(-1, 1),
        ), dim=1))
        self.total_steps += self.environments
        self.capture_seconds += perf_counter() - start

    def publish(self, iteration, elapsed):
        import torch

        start = perf_counter()
        clip = torch.stack(self.pending).detach().cpu().numpy()
        poses = torch.stack(self.pending_poses).detach().cpu().numpy() if self.pending_poses else None
        self.archive.publish(iteration, elapsed, self.total_steps, clip, poses)
        self.pending.clear()
        self.pending_poses.clear()
        self.capture_seconds += perf_counter() - start

    def close(self):
        self.archive.close()
