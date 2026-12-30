"""External MJLab reference for the SONIC 089 velocity-tracking workload."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

import argparse
import os
from dataclasses import asdict, replace
from importlib.metadata import distribution, version
import json
from pathlib import Path
from statistics import median
from time import perf_counter

import torch
import warp as wp
import mujoco
import mujoco_warp
from mujoco_warp import DeterminismType, OverflowType
import mjlab
from mjlab.sim import Simulation
from mjlab.tasks.velocity.config.g1.env_cfgs import unitree_g1_flat_env_cfg
from mjlab.tasks.velocity.config.g1.rl_cfg import unitree_g1_ppo_runner_cfg
from mjlab.utils.torch import configure_torch_backends
import rsl_rl
from rsl_rl.algorithms import PPO

from reference import load, start_state
from training_rollout import PolicySignals, Sonic089Rollout, TrainingProfile, train


def verify_reference(source, libraries):
    """Reject stale modules even when version metadata on sys.path looks correct."""
    release = "4.1.0" if libraries is not None else "4.2.0"
    core = "mujoco" if libraries is not None else "mujoco-core"
    if source is not None and Path(mjlab.__file__).resolve().parent != (source / "mjlab").resolve():
        raise RuntimeError(f"Expected MJLab from {source}, found {mjlab.__file__}")
    for name, module, expected in (
        (core, mujoco, release), ("mujoco-warp", mujoco_warp, release),
        ("rsl-rl-lib", rsl_rl, "5.5.2"), ("warp-lang", wp, "1.20.1"),
    ):
        package = distribution(name)
        actual = Path(module.__file__).resolve().parent
        installed = Path(package.locate_file(module.__name__)).resolve()
        if package.version != expected or actual != installed:
            raise RuntimeError(f"Expected {name} {expected} at {installed}, found {package.version} and {actual}")
        if libraries is not None and name in (core, "mujoco-warp"):
            if actual != (libraries / module.__name__).resolve():
                raise RuntimeError(f"Expected {name} from {libraries}, found {actual}")
    if (mujoco.mj_versionString(), mujoco_warp.__version__, wp.__version__) != (release, release, "1.20.1"):
        raise RuntimeError(f"Expected MuJoCo and MuJoCo Warp {release} with Warp 1.20.1")


ORDER_CONTROLS = {
    "contacts-and-rows": DeterminismType.CONTACTS | DeterminismType.CONSTRAINT,
    "atomics": DeterminismType.ATOMICS,
    "atomics-and-contacts": DeterminismType.ATOMICS | DeterminismType.CONTACTS,
    "atomics-and-rows": DeterminismType.ATOMICS | DeterminismType.CONSTRAINT,
}


class CaptureSimulation(Simulation):
    """Verify the Warp kernel mode at the point MJLab captures its CUDA graphs."""

    def __init__(self, *args, deterministic, order_control=None, **kwargs):
        self.expected = DeterminismType.ALL if deterministic else DeterminismType.NONE
        if order_control:
            self.expected = ORDER_CONTROLS[order_control]
        self.captured_mode = None
        super().__init__(*args, **kwargs)
        if self.captured_mode != self.expected or self.wp_model.opt.deterministic != self.expected:
            raise RuntimeError("MJLab did not capture the requested Warp determinism mode")

    def create_graph(self):
        options = self.wp_model.opt
        if self.expected != DeterminismType.NONE:
            options.deterministic = int(self.expected)
        self.captured_mode = options.deterministic
        if self.captured_mode != self.expected:
            raise RuntimeError(f"Expected Warp determinism {self.expected}, got {self.captured_mode}")
        super().create_graph()


class MjlabSonic089(Sonic089Rollout):
    def __init__(self, simulation, signals, episode_length):
        self.simulation = simulation
        self.max_episode_length = episode_length
        super().__init__(simulation.wp_model, simulation.wp_data, simulation.step_graph, signals)

    def reset(self, mask):
        indices = mask.nonzero().flatten()
        if indices.numel():
            self.simulation.reset(indices)
            self.position[indices] = self.signals.pose
            self.velocity[indices] = self.signals.velocity
            self.episode_length_buf[indices] = 0
            self.actions[indices] = 0
        return indices.numel() > 0

    def advance_physics(self):
        self.simulation.step()


def checked_limits(environment):
    """Read sticky iteration flags at sample end, after the last per-world reset."""
    status = wp.to_torch(environment.data.overflow)
    iteration_limits = int(OverflowType.ITERATIONS | OverflowType.LS_ITERATIONS)
    if environment.signals.status.any() or (status & ~iteration_limits).any():
        raise RuntimeError("AgiBot rollout reported a policy-signal failure or physics capacity error")
    return (status & iteration_limits).count_nonzero().item()


def rollout_sample(environment, steps, seed, config):
    from copy import deepcopy

    torch.manual_seed(seed)
    with torch.inference_mode():
        environment.reset(torch.ones(environment.num_envs, dtype=torch.bool, device=environment.device))
        environment.evaluate()
        observation = environment.observation()
    actor = PPO.construct_algorithm(observation, environment, deepcopy(config), str(environment.device)).actor
    with torch.inference_mode():
        for _ in range(2):
            observation, *_ = environment.step(actor(observation, stochastic_output=True))
        torch.cuda.synchronize()
        start = perf_counter()
        for _ in range(steps):
            observation, reward, *_ = environment.step(actor(observation, stochastic_output=True))
        torch.cuda.synchronize()
        seconds = perf_counter() - start
        if not torch.isfinite(observation["policy"]).all() or not torch.isfinite(reward).all():
            raise RuntimeError("Nonfinite AgiBot rollout")
        limited_worlds = checked_limits(environment)
    return dict(transitions=steps * environment.num_envs, wall_seconds=seconds,
                transitions_per_wall_second=steps * environment.num_envs / seconds,
                worlds_with_iteration_flags=limited_worlds)


def profiled_training(environment, decisions, updates, seed, config):
    profile = TrainingProfile()
    advance = environment.advance_physics

    def measured_physics():
        with profile.phase("physics substep"):
            advance()

    capture = bool(os.environ.get("RUMOCA_MJLAB_NSYS_CAPTURE"))
    environment.advance_physics = measured_physics
    if capture:
        torch.cuda.profiler.start()
    try:
        return train(environment, decisions, updates, seed, config, profile)
    finally:
        if capture:
            torch.cuda.profiler.stop()
        environment.advance_physics = advance


def measure(args, worlds):
    task = unitree_g1_flat_env_cfg()
    agent = unitree_g1_ppo_runner_cfg(terrain="flat")
    if args.seed is not None:
        agent = replace(agent, seed=args.seed)
    config = asdict(agent)
    config["obs_groups"] = {"actor": ["policy"], "critic": ["policy"]}
    config["multi_gpu"] = None
    for network in (config["actor"], config["critic"]):
        for key in ("cnn_cfg", "distribution_cfg", "rnn_type", "rnn_hidden_dim", "rnn_num_layers"):
            if key in network and (key.startswith("rnn_") or network[key] is None):
                network.pop(key)
    # Measure the robot separately from Python imports, framework startup and PPO.
    model_start = perf_counter()
    model = load(args.xml)
    model_loaded = perf_counter()
    task.sim.mujoco.apply(model)
    pose = start_state(model, "collision")
    pose.qvel[:] = 0
    motors = [*range(12, 29), *range(12)]
    joints = model.actuator_trnid[motors, 0]
    seconds = task.sim.mujoco.timestep * task.decimation
    if task.decimation != 4 or seconds != 0.020:
        raise RuntimeError(f"Expected four 5 ms physics substeps per action, got {seconds} s")
    stream = wp.Stream("cuda:0")
    with wp.ScopedStream(stream), torch.cuda.stream(wp.stream_to_torch(stream)):
        if args.capture_policy is not None or args.capture_sampling is not None or args.preallocate_adam:
            if agent.num_steps_per_env != 24:
                raise RuntimeError("Expected a 24-decision MJLab rollout")
            sim = CaptureSimulation(args.physics_batch or worlds, task.sim, model, device="cuda:0",
                                    deterministic=args.deterministic, order_control=args.order_control)
        else:
            sim = Simulation(worlds, task.sim, model, device="cuda:0")
        if not sim.use_cuda_graph or sim.step_graph is None or sim.reset_graph is None:
            raise RuntimeError("MJLab did not capture its CUDA graphs")
        wp.synchronize_stream(stream)
        physics_ready = perf_counter()
        print(f"AgiBot {worlds} worlds, MJCF load and compile {model_loaded - model_start:.6f} s, "
              f"through GPU physics graph setup {physics_ready - model_start:.6f} s", flush=True)
        signals = PolicySignals(args.signals, worlds, pose, motors,
                                model.jnt_qposadr[joints], model.jnt_dofadr[joints])
        try:
            physics = sim
            if args.physics_batch:
                from physics_batches import PhysicsBatches

                print(f"Untimed deterministic check, {worlds} worlds in physics batches of {args.physics_batch}",
                      flush=True)
                physics = PhysicsBatches(sim, worlds)
            environment = MjlabSonic089(physics, signals, round(task.episode_length_s / seconds))
            if args.capture_policy is not None:
                from policy_capture import PolicyCapture

                with PolicyCapture(worlds) as capture:
                    if args.deterministic:
                        capture.watch_physics(environment, sim.captured_mode == DeterminismType.ALL)
                    train(environment, agent.num_steps_per_env, 1, agent.seed, config, capture=capture)
            elif args.capture_sampling is not None:
                from sampling_capture import SamplingCapture

                deterministic = sim.captured_mode == DeterminismType.ALL
                with SamplingCapture(args.capture_sampling, worlds, args.updates, deterministic) as capture:
                    if deterministic or args.capture_physics:
                        capture.watch_physics(environment)
                    train(environment, agent.num_steps_per_env, args.updates, agent.seed, config, capture=capture)
                if args.seed is not None:
                    (args.capture_sampling / "seed.bin").write_bytes(agent.seed.to_bytes(4, "little"))
            elif args.rollout_steps is None:
                settings = {"preallocate_adam": True} if args.preallocate_adam else {}
                # The paired Rust harness warms up one complete sample, including every update.
                warmup_updates = args.updates if args.preallocate_adam else 1
                train(environment, agent.num_steps_per_env, warmup_updates, agent.seed, config, **settings)
                training = profiled_training if args.profile else train
                samples = []
                for _ in range(args.repeats):
                    sample = training(environment, agent.num_steps_per_env, args.updates, agent.seed,
                                      config, **settings)
                    sample["worlds_with_iteration_flags"] = checked_limits(environment)
                    samples.append(sample)
            else:
                samples = [rollout_sample(environment, args.rollout_steps, agent.seed, config)
                           for _ in range(args.repeats)]
        finally:
            wp.synchronize_stream(stream)
            signals.kernel.close()
        if args.capture_policy is not None:
            capture.write(args.capture_policy)
        elif args.capture_sampling is not None:
            capture.finish()
        directory = args.capture_policy or args.capture_sampling
        if directory is not None:
            (directory / "njmax.bin").write_bytes(int(sim.wp_data.njmax).to_bytes(4, "little"))
            groups = worlds // sim.wp_data.nworld
            (directory / "naconmax.bin").write_bytes((groups * int(sim.wp_data.naconmax)).to_bytes(4, "little"))
            if args.physics_batch:
                (directory / "physics_batch.bin").write_bytes(args.physics_batch.to_bytes(4, "little"))
            if args.order_control:
                # Keep the actual captured mask on both the learner and the physics frames.
                mask = int(sim.captured_mode).to_bytes(1, "little")
                for index in range(1, args.updates + 1):
                    (directory / f"update-{index:03d}/physics/warp_control.bin").write_bytes(mask)
                (directory / "warp_control.bin").write_bytes(mask)
            return
    return dict(worlds=worlds, steps_per_env=args.rollout_steps or agent.num_steps_per_env,
                measurement="rollout" if args.rollout_steps else "rollout and PPO", decision_seconds=seconds,
                physics=asdict(task.sim.mujoco), policy=config,
                transitions_per_second=median(row["transitions_per_wall_second"] for row in samples),
                samples=samples, device=torch.cuda.get_device_name(),
                preallocate_adam=args.preallocate_adam,
                warmup_updates=warmup_updates if args.rollout_steps is None else None,
                default_graph_verified=bool(isinstance(sim, CaptureSimulation)
                                            and sim.captured_mode == DeterminismType.NONE),
                simulator="MJLab CUDA graph" if args.warp41_libraries is None else "MJLab Warp 4.1 compatibility",
                mujoco_warp=version("mujoco-warp"), rsl_rl=version("rsl-rl-lib"))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("signals", type=Path)
    parser.add_argument("--mjlab-source", type=Path)
    parser.add_argument("--warp41-libraries", type=Path)
    parser.add_argument("--worlds", nargs="+", required=True, type=int)
    parser.add_argument("--updates", type=int, default=3)
    parser.add_argument("--repeats", type=int, default=3)
    parser.add_argument("--seed", type=int)
    parser.add_argument("--rollout-steps", type=int)
    parser.add_argument("--profile", action="store_true")
    parser.add_argument("--preallocate-adam", action="store_true")
    capture = parser.add_mutually_exclusive_group()
    capture.add_argument("--capture-policy", type=Path)
    capture.add_argument("--capture-sampling", type=Path)
    parser.add_argument("--capture-physics", action="store_true")
    parser.add_argument("--order-control", choices=ORDER_CONTROLS)
    parser.add_argument("--deterministic", action="store_true")
    parser.add_argument("--physics-batch", type=int)
    args = parser.parse_args()
    if args.capture_physics and (args.capture_sampling is None or args.deterministic):
        parser.error("--capture-physics requires default-mode --capture-sampling")
    if args.order_control and not args.capture_physics:
        parser.error("--order-control requires an untimed --capture-physics trace")
    if args.physics_batch is not None:
        if args.capture_sampling is None or not args.deterministic:
            parser.error("--physics-batch requires --capture-sampling and --deterministic")
        if not 0 < args.physics_batch < args.worlds[0] or args.worlds[0] % args.physics_batch:
            parser.error("--physics-batch must be a positive proper divisor of the world count")
    if args.seed is not None and (not 0 <= args.seed < 2**32 or args.deterministic):
        parser.error("--seed requires an unsigned 32-bit seed and default Warp reductions")
    if args.preallocate_adam and (args.profile or args.capture_policy or args.capture_sampling
                                  or args.rollout_steps is not None):
        parser.error("--preallocate-adam requires an unprofiled training measurement")
    if args.deterministic and args.capture_policy is None and args.capture_sampling is None:
        parser.error("--deterministic requires --capture-policy or --capture-sampling")
    verify_reference(args.mjlab_source, args.warp41_libraries)
    if args.capture_policy is not None:
        if args.updates != 1 or args.repeats != 1 or args.profile or args.rollout_steps is not None:
            parser.error("--capture-policy requires --updates 1 --repeats 1 without --profile or --rollout-steps")
        if len(args.worlds) != 1 or not 4 <= args.worlds[0] <= 32:
            parser.error("--capture-policy requires one --worlds count from 4 to 32")
        args.capture_policy.mkdir(parents=True)
    if args.capture_sampling is not None:
        if not 1 <= args.updates <= 41 or args.repeats != 1 or args.profile or args.rollout_steps is not None:
            parser.error("--capture-sampling requires --updates 1..41 --repeats 1 without --profile or --rollout-steps")
        if len(args.worlds) != 1 or not 1 <= args.worlds[0] <= 8192:
            parser.error("--capture-sampling requires one --worlds count from 1 to 8192")
        args.capture_sampling.mkdir(parents=True)
    configure_torch_backends()
    wp.init()
    for worlds in args.worlds:
        result = measure(args, worlds)
        if result is not None:
            print(json.dumps(result), flush=True)
        else:
            directory = args.capture_policy or args.capture_sampling
            (directory / "mujoco_warp.txt").write_text(f"{mujoco_warp.__version__}\n", encoding="ascii")


if __name__ == "__main__":
    main()
