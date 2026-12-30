# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Start Pollen's Velocity2 release run from scratch with either PPO learner.

Use cargo xtask verify microduck-teacher to check the source and release
checksums before import. The shared-physics control isolates learner timing.
"""

import argparse
from contextlib import ExitStack
from dataclasses import asdict
from importlib.metadata import version
import json
from pathlib import Path
from time import perf_counter
from unittest.mock import patch

import torch

from capture_learner import capture_update
from export_actor import export
from initial_worlds import batched_put_data
from pollen_reference import TASK, release_config, steps, train
from pollen_scene import Snapshot, initial_networks
from rollout import MJLabRolloutCapture
from train import Training, execute, library, view
from training_scene import check_recipe
from velocity2_storage import STORAGE, reset_storage


def recipe(args):
    config = release_config(args, original=True)
    check_recipe(config)
    bundle = json.loads((args.bundle / "bundle.json").read_text())
    command = ["uv", "run", "train", TASK, "--env.scene.num-envs", "4096",
               "--agent.max-iterations", "10000"]
    if (bundle["command"] != command or bundle["loaded_from"] is not None or bundle["teachers"]
            or config.agent.max_iterations != 10000 or config.agent.seed != 42 or config.agent.resume
            or config.agent.save_interval != 250):
        raise ValueError("Unexpected walking teacher recipe")
    packages = {k: version(k) for k in ("mjlab", "rsl-rl-lib", "mujoco-warp", "warp-lang",
                "mujoco", "torch", "better-actuator-models", "numpy", "scipy", "trimesh")}
    if (packages["torch"].split("+")[0] != "2.9.1" or torch.version.cuda != "12.8"
            or packages["better-actuator-models"] != "1.0.1"):
        raise ValueError("Expected Pollen's Torch 2.9.1 cu128 and BAM 1.0.1")
    metadata = dict(task=TASK, revision=bundle["code"]["commit"], packages=packages,
                    worlds=args.worlds, seed=config.agent.seed, record_worlds=args.record_worlds,
                    original_command=command, iterations=config.agent.max_iterations,
                    updates=args.updates, gpu=torch.cuda.get_device_name(0),
                    physics="rumoca-cuda" if args.rumoca_physics else "mujoco-warp",
                    learner="rumoca-cuda" if args.rumoca_ppo else "rsl-rl",
                    reference_checkpoint_sha256=bundle["checkpoint_sha256"], capture=args.capture)
    metadata["reset_storage"] = STORAGE
    if args.reuse_contacts:
        metadata["reuse_contacts"] = True
    if args.reset_weights:
        metadata["reset_weights"] = True
    if args.evaluate:
        metadata.update(reset_seed=config.agent.seed + 1, learner="frozen-rsl-rl", updates=0,
                        physics="rumoca-cuda" if args.evaluation_plant else "mujoco-warp",
                        evaluation_steps=args.evaluation_steps)
        if args.straight_walk:
            metadata["command_profile"] = "forward-0.25-neutral-v1"
        if args.curriculum_step is not None:
            metadata["curriculum_step"] = args.curriculum_step
    (args.output / "run.json").write_text(json.dumps(metadata, indent=2) + "\n")
    return config


def verify_robot(env):
    m = env.sim.mj_model
    if (m.nq, m.nv, m.nu, m.njnt) != (35, 34, 14, 29) or not m.nhfield:
        raise ValueError("Expected the 14-motor rough terrain backlash robot")
    for i in range(1, m.njnt, 2):
        name = m.joint(i).name.removeprefix("robot/")
        if (m.joint(i+1).name != f"robot/passive_{name}_backlash"
                or int(m.jnt_qposadr[i]) != 6+i or int(m.jnt_qposadr[i+1]) != 7+i):
            raise ValueError("Unexpected encoder joint order")


def snapshot(args, learner, obs):
    save = Snapshot(args.output / "initial")
    initial_networks(save, learner, obs)
    save.finish(worlds=args.worlds, seed=args.seed)


def archive(vec, args):
    if not args.record_worlds:
        return None
    backend = "rumoca-cuda" if args.rumoca_physics else "mujoco-warp"
    return MJLabRolloutCapture(vec, args.output / "rollouts", args.record_worlds, False, backend=backend)


class TeacherTraining(Training):
    layout = (14, 61, 76)

    def bind(self, fields):
        if set(fields) != {"event", "actor", "critic"}:
            raise ValueError("Unexpected environment binding for the walking teacher")
        for name, width in zip(("actor", "critic"), self.layout[1:], strict=True):
            obs = self.obs[name]
            if (obs.shape != (self.args.worlds, width) or obs.device != torch.device("cuda:0")
                    or obs.dtype != torch.float32):
                raise ValueError(f"Unexpected initial {name} observation")
            view(fields[name], *obs.shape).copy_(obs)
        self.archive = archive(self.vec, self.args)
        torch.cuda.synchronize()
        self.started = perf_counter()

    def report(self, result):
        if self.args.reset_weights:
            result["weight_batches"] = self.weights.calls
        if self.args.reuse_contacts:
            result["reused_contacts"] = int(self.plant.bindings.data["geometry_cache"][3])
        super().report(result)
        update = result["update"]
        if update == self.args.updates or (update-1) % self.args.save_interval == 0:
            weights = export(self.args.output / f"checkpoint-{update}")
            torch.save(weights, self.args.output / f"model_{update-1}.pt")


@torch.inference_mode()
def rumoca(args, runner):
    modules, bridge, blas = args.rumoca_ppo
    vec = runner.env
    vec.episode_length_buf = torch.randint_like(vec.episode_length_buf, high=int(vec.max_episode_length))
    obs = vec.get_observations().to(vec.device)
    snapshot(args, runner.alg, obs)
    options = dict(physics="velocity2_warp", initial=args.output / "initial", resume=None,
                   learner=modules, blas=blas, output=args.output, worlds=args.worlds,
                   updates=args.updates, save_interval=args.save_interval, seed=args.seed)
    trainer = TeacherTraining(vec, obs, library(bridge), args)
    with ExitStack() as context:
        if args.rumoca_physics:
            options["physics"] = {"velocity2": native_plant(args, trainer, context)}
        execute(trainer, options, native_physics=bool(args.rumoca_physics))


def native_plant(args, trainer, context):
    from teacher_plant import Velocity2Plant

    sim = trainer.vec.unwrapped.sim
    trainer.plant = Velocity2Plant(sim, trainer.lib.rumoca_pollen_tick)
    bindings = trainer.plant.bindings
    if args.reuse_contacts:
        bindings.data["geometry_cache"] = bindings.data["status"].new_empty(4)
    if args.reset_weights:
        from teacher_reset import ResetWeights

        trainer.weights = ResetWeights(sim, trainer.plant)
        context.enter_context(patch.object(sim, "recompute_constants", trainer.weights))
    request = bindings.request(args.rumoca_physics)
    if args.reuse_contacts:
        request["reuse_contacts"] = True
    if args.reset_weights:
        request["reset_weights"] = True
    return request


def reference(args, runner):
    vec = runner.env
    step = vec.step
    observe = vec.get_observations
    samples = archive(vec, args)
    rewards, dones = [], []
    start = None

    def first():
        nonlocal start
        obs = observe()
        if start is None:
            snapshot(args, runner.alg, obs)
            torch.cuda.synchronize()
            start = perf_counter()
        return obs

    def record(action):
        obs, reward, done, extra = step(action)
        rewards.append(reward.clone())
        dones.append(done.clone())
        if samples:
            samples.record(action, reward, done)
        return obs, reward, done, extra

    def log(it, collect_time, learn_time, loss_dict, learning_rate, **_):
        torch.cuda.synchronize()
        elapsed = perf_counter() - start
        if len(rewards) != 24 or len(dones) != 24 or steps(runner.alg) != (it+1)*20:
            raise RuntimeError("Incomplete walking teacher update")
        row = dict(update=it+1, elapsed=elapsed, steps=(it+1)*24*args.worlds,
                   mean_reward=float(torch.stack(rewards).double().mean()),
                   terminations=int(torch.stack(dones).sum()), learning_rate=learning_rate,
                   collection_seconds=collect_time, learning_seconds=learn_time, **loss_dict)
        if samples:
            samples.publish(it, elapsed)
        rewards.clear()
        dones.clear()
        line = json.dumps(row, allow_nan=False)
        print(line, file=results, flush=True)
        print(line, flush=True)
        if not args.capture and (it % args.save_interval == 0 or it == args.through):
            # The velocity runner also exports ONNX for its remote logger.
            # Keep the same local MJLab checkpoint contract for both learners.
            train.MjlabOnPolicyRunner.save(runner, str(args.output / f"model_{it}.pt"))

    with ExitStack() as context:
        results = context.enter_context((args.output / "metrics.jsonl").open("x"))
        if samples:
            context.callback(samples.close)
        if args.capture:
            context.enter_context(capture_update(runner.alg, args.worlds, args.output / "capture",
                                                 (61, 76, 14)))
        context.enter_context(patch.object(vec, "get_observations", first))
        context.enter_context(patch.object(vec, "step", record))
        context.enter_context(patch.object(runner.logger, "log", log))
        runner.learn(num_learning_iterations=args.updates, init_at_random_ep_len=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--bundle", type=Path, required=True)
    parser.add_argument("--worlds", type=int, required=True)
    parser.add_argument("--through", type=int, required=True)
    parser.add_argument("--record-worlds", type=int, required=True)
    parser.add_argument("--capture", action="store_true")
    parser.add_argument("--rumoca-ppo", nargs=3, type=Path)
    parser.add_argument("--rumoca-physics", type=Path)
    parser.add_argument("--reuse-contacts", action="store_true")
    parser.add_argument("--reset-weights", action="store_true")
    parser.add_argument("--evaluate", type=Path)
    parser.add_argument("--evaluation-plant", nargs=2, type=Path)
    parser.add_argument("--evaluation-steps", type=int, default=250)
    parser.add_argument("--straight-walk", action="store_true")
    parser.add_argument("--curriculum-step", type=int)
    args = parser.parse_args()
    if args.curriculum_step is not None and (not args.evaluate or not 0 <= args.curriculum_step <= 240000):
        parser.error("--curriculum-step requires --evaluate and a step within the 10,000 updates")
    if args.straight_walk and not args.evaluate:
        parser.error("--straight-walk requires --evaluate")
    if args.evaluate and (args.rumoca_ppo or args.capture or args.record_worlds):
        parser.error("frozen evaluation is separate from training and capture")
    if args.evaluation_plant and not args.evaluate:
        parser.error("--evaluation-plant requires --evaluate")
    if args.rumoca_physics and not args.rumoca_ppo:
        parser.error("--rumoca-physics requires --rumoca-ppo")
    if args.reuse_contacts and not args.rumoca_physics:
        parser.error("--reuse-contacts requires --rumoca-physics")
    if args.reset_weights and not args.rumoca_physics:
        parser.error("--reset-weights requires --rumoca-physics")
    args.output = Path.cwd()
    args.updates = args.through + 1
    args.start_update = 0
    train.configure_torch_backends()
    config = recipe(args)
    args.seed = config.agent.seed
    args.save_interval = config.agent.save_interval
    budget = (f"for {args.evaluation_steps} frozen decisions" if args.evaluate
              else f"through iteration {args.through}")
    print(f"Starting {args.worlds} {TASK} worlds {budget}", flush=True)
    with batched_put_data(), reset_storage():
        base = train.ManagerBasedRlEnv(cfg=config.env, device="cuda:0")
    try:
        verify_robot(base)
        vec = train.RslRlVecEnvWrapper(base, clip_actions=config.agent.clip_actions)
        agent = asdict(config.agent)
        agent["upload_model"] = False
        runner = train.load_runner_cls(TASK)(vec, agent, log_dir=None, device="cuda:0")
        if args.evaluate:
            from teacher_evaluation import evaluate
            evaluate(args, runner)
            return
        (rumoca if args.rumoca_ppo else reference)(args, runner)
        if base.common_step_counter != args.updates * 24:
            raise RuntimeError("Unexpected curriculum counter")
    finally:
        base.close()


if __name__ == "__main__":
    main()
