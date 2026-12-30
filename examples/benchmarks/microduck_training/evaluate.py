"""Score a MicroDuck benchmark checkpoint in the common MuJoCo Warp environment."""

import argparse
from copy import deepcopy
from dataclasses import asdict
from hashlib import sha256
import json
import os
from pathlib import Path
from statistics import mean


FLAT_WALKING = "Mjlab-Velocity-Flat-MicroDuck"


def set_walking_command(config, speed):
    twist = config.commands["twist"]
    twist.ranges.lin_vel_x = (speed, speed)
    twist.ranges.lin_vel_y = (0.0, 0.0)
    twist.ranges.ang_vel_z = (0.0, 0.0)
    twist.rel_heading_envs = 0.0
    twist.rel_standing_envs = 0.0
    twist.rel_world_envs = 0.0
    twist.rel_forward_envs = 0.0
    twist.rel_turn_in_place_envs = 0.0
    twist.init_velocity_prob = 0.0
    config.curriculum.pop("standing_envs", None)


def set_head_pose_ranges(config, limits):
    config.commands["head_pose"].ranges = tuple((-limit, limit) for limit in limits)
    config.curriculum.pop("head_pose_range", None)


class WalkingDiagnostics:
    """Observe the first episode while leaving mjlab's automatic resets intact."""

    def __init__(self, config, steps):
        from mjlab.managers.recorder_manager import RecorderTerm, RecorderTermCfg

        class TerminalFrame(RecorderTerm):
            def record_pre_reset(recorder, env_ids):
                self.before_reset(recorder._env, env_ids)

        config.recorders["walking_evaluation"] = RecorderTermCfg(func=TerminalFrame)
        self.steps = steps
        self.entity = config.commands["twist"].entity_name

    def world_xy(self, env):
        # At record_pre_reset, xpos still lags integration by one substep.
        # The free joint's translation in qpos is already in the world frame.
        addresses = env.scene[self.entity].data.indexing.free_joint_q_adr
        if len(addresses) != 7:
            raise RuntimeError("Walking evaluation requires one floating base")
        return env.sim.data.qpos[:, addresses[:2]]

    def begin(self, env):
        import torch

        self.origin = self.world_xy(env).clone()
        self.terminal = torch.zeros_like(self.origin)
        self.ended = torch.zeros(env.num_envs, dtype=torch.bool, device=env.device)
        self.completed = torch.zeros_like(self.ended)
        self.minimum = self.origin.new_full((3,), float("inf"))
        self.maximum = -self.minimum

    def before_reset(self, env, ids):
        first = ids[~self.ended[ids]]
        self.terminal[first] = self.world_xy(env)[first]
        self.ended[first] = True
        # A normal episode time limit on the very last scheduled frame is
        # completion. A simultaneous fall or out-of-bounds reset is a failure.
        terms = env.termination_manager
        timeout_only = terms.get_term("time_out")[first]
        for name in terms.active_terms:
            if name != "time_out":
                timeout_only &= ~terms.get_term(name)[first]
        self.completed[first] = timeout_only & (env.episode_length_buf[first] == self.steps)

    def observe_command(self, env):
        import torch

        twist = env.command_manager.get_command("twist")
        self.minimum = torch.minimum(self.minimum, twist.amin(dim=0))
        self.maximum = torch.maximum(self.maximum, twist.amax(dim=0))

    def report(self, env, alive, speed):
        import torch

        expected = self.minimum.new_tensor([speed, 0.0, 0.0])
        if not torch.equal(self.minimum, expected) or not torch.equal(self.maximum, expected):
            raise RuntimeError(f"Walking command drifted: {self.minimum.tolist()} to {self.maximum.tolist()}")
        if not torch.equal(self.ended, ~alive):
            raise RuntimeError("Terminal positions do not cover the first resets")
        end = torch.where(alive[:, None], self.world_xy(env), self.terminal)
        displacement = torch.linalg.vector_norm(end - self.origin, dim=1)
        if not bool(displacement.isfinite().all()):
            raise RuntimeError("Nonfinite first-episode displacement")
        return dict(
            forward_command_min_mps=float(self.minimum[0]),
            forward_command_max_mps=float(self.maximum[0]),
            mean_horizontal_displacement_m=float(displacement.mean()),
            survived_to_horizon_fraction=float((alive | self.completed).float().mean()),
        )


def onnx_policy(checkpoint, actor_width, action_width):
    import onnxruntime as ort
    import torch

    options = ort.SessionOptions()
    options.intra_op_num_threads = 1
    options.inter_op_num_threads = 1
    session = ort.InferenceSession(str(checkpoint), sess_options=options, providers=["CPUExecutionProvider"])
    (input_info,) = session.get_inputs()
    (output_info,) = session.get_outputs()
    if input_info.shape[-1] != actor_width or output_info.shape[-1] != action_width:
        raise ValueError(
            f"Policy expects {input_info.shape[-1]} observations and {output_info.shape[-1]} actions. "
            f"The task requires {actor_width} observations and {action_width} actions."
        )

    def infer(observed):
        actor = observed["actor"]
        (actions,) = session.run([output_info.name], {input_info.name: actor.cpu().numpy()})
        return torch.as_tensor(actions, device=actor.device)

    return infer


def score(protocol, checkpoint, *, device="cuda:0"):
    os.environ["MUJOCO_GL"] = "disable"
    os.environ.setdefault("WANDB_MODE", "disabled")
    import torch
    from mjlab.scripts import train
    from mjlab_microduck.layout import NECK_NAMES

    task, worlds, steps = (protocol[key] for key in ("task", "worlds", "steps"))
    config = train.TrainConfig.from_task(task)
    config.env.scene.num_envs = worlds
    walking = protocol.get("walking")
    if walking:
        set_walking_command(config.env, walking["forward_mps"])
        set_head_pose_ranges(config.env, walking["head_command_limits_rad"])
    base = train.load_runner_cls(task) or train.MjlabOnPolicyRunner
    results = []
    for seed in protocol["seeds"]:
        torch.manual_seed(seed)
        env_config = deepcopy(config.env)
        env_config.seed = seed
        diagnostics = WalkingDiagnostics(env_config, steps) if walking else None
        env = train.ManagerBasedRlEnv(cfg=env_config, device=device)
        try:
            # Apply the same initial curriculum point for every checkpoint.
            env.common_step_counter = protocol["curriculum_step"]
            wrapped = train.RslRlVecEnvWrapper(env, clip_actions=config.agent.clip_actions)
            wrapped.reset()
            observed = wrapped.get_observations()
            if checkpoint.suffix == ".onnx":
                policy = onnx_policy(checkpoint, observed["actor"].shape[-1], env.action_manager.total_action_dim)
            else:
                runner = base(wrapped, asdict(config.agent), device=device)
                runner.load(str(checkpoint), map_location=device)
                # mjlab restores the *training* curriculum counter on load.
                env.common_step_counter = protocol["curriculum_step"]
                policy = runner.get_inference_policy(device=device)
            with torch.inference_mode():
                returns = torch.zeros(worlds, dtype=torch.float64, device=device)
                alive = torch.ones(worlds, dtype=torch.bool, device=device)
                tracked = returns.clone()
                velocity_tracked = returns.clone()
                head_tracked = returns.clone()
                linear_squared_error = returns.clone()
                head_squared_error = returns.clone()
                first_episode_samples = returns.clone()
                if walking:
                    diagnostics.begin(env)
                    robot = env.scene[env_config.commands["twist"].entity_name]
                    neck, names = robot.find_joints_by_actuator_names(NECK_NAMES)
                    if tuple(names) != NECK_NAMES:
                        raise RuntimeError(f"Unexpected head joint order {names}")
                for _ in range(steps):
                    if walking:
                        diagnostics.observe_command(env)
                        head_command = env.command_manager.get_command("head_pose").clone()
                    observed, rewards, dones, _ = wrapped.step(policy(observed))
                    returns += rewards
                    if walking:
                        alive &= ~dones.reshape(-1).to(torch.bool)
                        velocity = robot.data.root_link_lin_vel_b[:, :2]
                        angular = robot.data.root_link_ang_vel_b[:, 2].abs()
                        error = (velocity[:, 0] - walking["forward_mps"]).square() + velocity[:, 1].square()
                        head_angle = robot.data.joint_pos[:, neck] - robot.data.default_joint_pos[:, neck]
                        head_error = (head_angle - head_command).square()
                        if not bool((error.isfinite() & angular.isfinite() & head_error.isfinite().all(dim=1)).all()):
                            raise RuntimeError(f"Nonfinite velocity or head pose for seed {seed}")
                        linear_squared_error += torch.where(alive, error, 0)
                        head_squared_error += torch.where(alive, head_error.mean(dim=1), 0)
                        first_episode_samples += alive
                        velocity_ok = (error <= walking["linear_tolerance_mps"] ** 2) & (
                            angular <= walking["yaw_tolerance_radps"]
                        )
                        head_ok = head_error.amax(dim=1) <= walking["head_tolerance_rad"] ** 2
                        velocity_tracked += alive & velocity_ok
                        head_tracked += alive & head_ok
                        tracked += alive & velocity_ok & head_ok
                if not bool(returns.isfinite().all()):
                    raise RuntimeError(f"Nonfinite evaluation return for seed {seed}")
                measurement = {"seed": seed, "mean_return": float(returns.mean())}
                if walking:
                    count = float(first_episode_samples.sum())
                    measurement.update(
                        **diagnostics.report(env, alive, walking["forward_mps"]),
                        score=float(tracked.sum()) / (steps * worlds),
                        velocity_tracking_fraction=float(velocity_tracked.sum()) / (steps * worlds),
                        head_tracking_fraction=float(head_tracked.sum()) / (steps * worlds),
                        survived_fraction=float(alive.float().mean()),
                        linear_rmse_mps=(float(linear_squared_error.sum()) / count) ** 0.5 if count else None,
                        head_rmse_rad=(float(head_squared_error.sum()) / count) ** 0.5 if count else None,
                    )
                else:
                    measurement["score"] = measurement["mean_return"]
                results.append(measurement)
        finally:
            env.close()
    return results


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("task_dir", type=Path)
    parser.add_argument("--seeds", type=int, nargs="+", default=[101, 102, 103])
    parser.add_argument("--worlds", type=int, default=64)
    parser.add_argument("--steps", type=int, default=1000)
    parser.add_argument("--curriculum-step", type=int, default=0)
    selection = parser.add_mutually_exclusive_group()
    selection.add_argument("--checkpoint", action="append")
    selection.add_argument("--all-checkpoints", action="store_true")
    args = parser.parse_args()
    if args.steps < 1 or args.worlds < 1 or args.curriculum_step < 0:
        parser.error("worlds and steps must be positive and curriculum step nonnegative")
    if min(args.seeds) < 0 or len(set(args.seeds)) != len(args.seeds):
        parser.error("evaluation seeds must be distinct and nonnegative")
    work = args.task_dir.resolve()
    run = json.loads((work / "metrics.json").read_text())
    manifest = json.loads((work.parent / "manifest.json").read_text())
    checkpoints = run["checkpoints"]
    chronological = sorted(checkpoints, key=checkpoints.get)
    names = chronological if args.all_checkpoints else args.checkpoint or chronological[-1:]
    protocol = dict(
        task=run["task"], evaluator="mujoco-warp",
        revision=manifest["revision"], dependency_lock_sha256=manifest["dependency_lock_sha256"],
        seeds=args.seeds, worlds=args.worlds, steps=args.steps, curriculum_step=args.curriculum_step,
        score="mean accumulated task reward across worlds and held-out seeds",
    )
    if run["task"] == FLAT_WALKING:
        protocol["walking"] = dict(
            forward_mps=0.25, linear_tolerance_mps=0.10, yaw_tolerance_radps=0.50,
            head_command_limits_rad=[0.25, 0.25, 0.35, 0.15], head_tolerance_rad=0.15,
        )
        protocol["score"] = "fraction of scheduled frames tracking velocity and all four head commands before the first termination"
    protocol_id = sha256(json.dumps(protocol, sort_keys=True).encode()).hexdigest()
    results = []
    for name in names:
        elapsed = checkpoints[name]
        values = score(protocol, work / name)
        results.append({
            "checkpoint": name, "training_seconds": elapsed,
            "score": mean(value["score"] for value in values), "measurements_by_seed": values,
        })
        data = dict(protocol=protocol, protocol_id=protocol_id, checkpoints=results)
        (work / "evaluation.json").write_text(json.dumps(data, indent=2, allow_nan=False) + "\n")
        print(json.dumps(results[-1]), flush=True)


if __name__ == "__main__":
    main()
