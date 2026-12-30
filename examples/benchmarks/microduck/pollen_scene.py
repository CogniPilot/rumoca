# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Untimed common random initialization and independent Pollen physics oracle.

The native executable receives only the initial/ directory. The optional sibling
oracle/ is for test assertions and must never supply a running training job.
"""

import argparse
from dataclasses import asdict
from hashlib import sha256
from importlib.metadata import version
import json
from pathlib import Path
from unittest.mock import patch

import numpy as np
import torch

from capture_walking_contact import (
    STATIC, RANDOMIZED, STATE, FRAMES, CONTACT, record_constraint_rows, servo_parameters, servo_state,
)
from evaluate import FLAT_WALKING, set_walking_command
from implicit_derivative import check_plant
from live_servo import check_contract


class Snapshot:
    """Typed little-endian fields with checksums, including the original shapes."""

    def __init__(self, path):
        path.mkdir(parents=True)
        self.path = path
        self.fields = {}

    def __call__(self, field, array):
        if field in self.fields:
            raise ValueError(f"Duplicate field {field}")
        if isinstance(array, torch.Tensor):
            array = array.detach().cpu().numpy()
        elif not isinstance(array, np.ndarray):
            array = array.numpy()
        dtype = "<f4" if array.dtype.kind == "f" else "<i4"
        value = np.ascontiguousarray(array, dtype=dtype)
        if not np.all(np.isfinite(value)) or not np.array_equal(value, array):
            raise ValueError(f"Unrepresentable values in {field}")
        data = value.tobytes()
        filename = self.path / f"{field}.bin"
        filename.parent.mkdir(parents=True, exist_ok=True)
        filename.write_bytes(data)
        self.fields[field] = dict(dtype=dtype, shape=list(value.shape), sha256=sha256(data).hexdigest())

    def finish(self, **metadata):
        (self.path / "layout.json").write_text(
            json.dumps(dict(**metadata, fields=self.fields), indent=2, sort_keys=True) + "\n"
        )


def initialize(worlds, seed, forward_mps=None, *, verify=None):
    from mjlab.scripts import train
    if version("rsl-rl-lib") != "5.0.1":
        raise RuntimeError("Expected Pollen's rsl-rl-lib 5.0.1")
    train.configure_torch_backends()
    config = train.TrainConfig.from_task(FLAT_WALKING)
    if verify is not None:
        verify(config)
    config.env.scene.num_envs = worlds
    if forward_mps is not None:
        set_walking_command(config.env, forward_mps)
        torch.manual_seed(seed)
    config.env.seed = config.agent.seed = seed
    config.agent.logger = "tensorboard"
    env = train.ManagerBasedRlEnv(cfg=config.env, device="cuda:0")
    vec = train.RslRlVecEnvWrapper(env, clip_actions=config.agent.clip_actions)
    factory = train.load_runner_cls(FLAT_WALKING) or train.MjlabOnPolicyRunner
    runner = factory(vec, asdict(config.agent), device="cuda:0")
    vec.episode_length_buf = torch.randint_like(vec.episode_length_buf, high=int(vec.max_episode_length))
    obs = vec.get_observations().to(runner.device)
    runner.alg.train_mode()
    check_plant(env.sim.wp_model)
    check_contract(env, env.scene["robot"].actuators[0])
    return vec, runner.alg, obs


def initial(save, env, learner, obs):
    model, data = env.sim.wp_model, env.sim.wp_data
    for name in ("timestep", "impratio_invsqrt", "tolerance", "ls_tolerance", "gravity"):
        save(name, getattr(model.opt, name))
    if (not model.opt.ls_parallel or model.opt.ls_iterations != 20 or model.opt.iterations != 10
            or np.float32(model.opt.ls_parallel_min_step) != np.float32(1e-6)):
        raise ValueError("Expected 3.8.1 parallel Newton search with 20 trials and 10 sweeps")
    save("meaninertia", model.stat.meaninertia)
    save("ccd_tolerance", model.opt.ccd_tolerance)
    save("ccd_iterations", np.array([model.opt.ccd_iterations], dtype=np.int32))
    for name in STATIC + RANDOMIZED + ("geom_rbound", "geom_aabb", "geom_solmix"):
        if name == "geom_adhesion":
            # The older pinned solver has no adhesive contact term.
            save(name, np.zeros(model.ngeom, dtype=np.float32))
        else:
            save(name, getattr(model, name))
    for name in STATE + ("ctrl", "qfrc_applied", "xfrc_applied", "qfrc_actuator",
                         "qfrc_bias", "qfrc_constraint", "time"):
        save(name, getattr(data, name))
    robot = env.scene["robot"]
    servo, = robot.actuators
    save("bam_motor", servo_parameters(servo))
    save("bam_supply", servo_state(servo)[0])
    save("dry", servo._dof_friction_force(21)[:, 6:])
    ring = servo._delay_buffer._buffer
    save("delay", torch.stack([ring._buffer[(ring._pointer - j) % 7] for j in range(6)], dim=-1))
    save("home", robot.data.default_joint_pos)
    save("encoder_bias", robot.data.encoder_bias)
    save("env_origins", env.scene.env_origins)
    save("episode_length", env.episode_length_buf)
    save("action", env.action_manager.action)
    base = env.observation_manager._group_obs_term_delay_buffer["actor"]
    delays = [base[k] for k in ("base_ang_vel", "projected_gravity", "joint_vel")]
    parts = [d._buffer[0] for d in delays]
    for field in ("current_lags", "_phase_offsets", "_step_count"):
        for delay in delays[:2]:
            x = getattr(delay, field)
            x = torch.as_tensor(x, device=env.device).expand(env.num_envs)
            parts.append((x % 64 if field == "_step_count" else x).float().unsqueeze(-1))
    commands = [env.command_manager.get_term(name) for name in ("twist", "head_pose", "body_pose", "mouth")]
    save("command", torch.cat([term.command for term in commands], dim=1))
    save("command_time", torch.stack([term.time_left for term in commands], dim=1))
    save("obs_history", torch.cat(parts, dim=1))
    save("imu_misalign_quat", env._imu_misalign_quat)
    initial_networks(save, learner, obs)


def initial_networks(save, learner, obs):
    for name in ("actor", "critic"):
        save(name, obs[name])
        network = getattr(learner, name)
        if network.obs_normalizer.count.item() != 0 or len(network.mlp) != 7:
            raise ValueError("Expected untrained Pollen actor and critic")
        for index, layer in enumerate(list(network.mlp)[::2]):
            save(f"{name}/000/w{index}", layer.weight)
            save(f"{name}/000/b{index}", layer.bias)
    save("actor/000/std_param", learner.actor.distribution.std_param)


def sense(save, sim):
    data = sim.wp_data
    for name in FRAMES + STATE + ("geom_xmat", "ximat", "cvel", "sensordata", "time"):
        if name not in ("geom_xquat", "xiquat", "M"):
            save(name, getattr(data, name))
    save("M", data.qM.numpy()[:, :21, :21])
    count = data.nacon.numpy()
    if not 0 <= count[0] <= data.naconmax:
        raise ValueError("Contact overflow")
    save("nacon", count)
    save("Ma", data.efc.Ma.numpy()[:, :21])
    record_constraint_rows(data, save, capacity=128)
    for name in CONTACT:
        if name != "geomcollisionid":
            save(f"contact_{name}", getattr(data.contact, name).numpy()[:count[0]])


@torch.inference_mode()
def oracle(path, vec, learner, obs, steps):
    sim = vec.unwrapped.sim
    execute = sim.step
    index = 0
    servo, = vec.unwrapped.scene["robot"].actuators

    def step():
        nonlocal index
        save = Snapshot(path / f"tick{index:04}")
        for field in STATE:
            save(f"pre_{field}", getattr(sim.wp_data, field))
        save("lag", servo._delay_buffer.current_lags)
        save("ctrl", sim.wp_data.ctrl)
        for name in RANDOMIZED:
            save(name, getattr(sim.wp_model, name))
        for name in ("qfrc_applied", "xfrc_applied", "time"):
            save(f"pre_{name}", getattr(sim.wp_data, name))
        execute()
        sense(save, sim)
        save.finish()
        index += 1

    with patch.object(sim, "step", step):
        for i in range(steps):
            save = Snapshot(path / f"step{i:04}")
            action = learner.act(obs)
            save("action", action)
            obs, reward, done, extras = vec.step(action)
            save("actor", obs["actor"])
            save("critic", obs["critic"])
            save("reward", reward)
            save("done", done)
            save("timeout", extras["time_outs"])
            save.finish()
            learner.process_env_step(obs, reward, done, extras)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--worlds", type=int, default=16)
    parser.add_argument("--seed", type=int, default=42)
    parser.add_argument("--oracle-steps", type=int, default=0)
    args = parser.parse_args()
    if not 1 <= args.worlds <= 8192 or not 0 <= args.oracle_steps <= 24:
        parser.error("Expected 1..8192 worlds and 0..24 untimed control steps")
    vec, learner, obs = initialize(args.worlds, args.seed)
    try:
        save = Snapshot(args.output / "initial")
        initial(save, vec.unwrapped, learner, obs)
        save.finish(task=FLAT_WALKING, seed=args.seed, worlds=args.worlds)
        if args.oracle_steps:
            oracle(args.output / "oracle", vec, learner, obs, args.oracle_steps)
    finally:
        vec.close()


if __name__ == "__main__":
    main()
