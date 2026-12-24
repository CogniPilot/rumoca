# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

"""Compare two MicroDuck PPO runs with shared realized parameters and random draws."""

import argparse
from contextlib import ExitStack, closing
from dataclasses import asdict
from hashlib import file_digest
import json
from pathlib import Path
import random

import torch
import numpy as np
import warp as wp
from mujoco_warp._src.types import DeterminismType
from mjlab.scripts import train

from reference import GPU_PACKAGES, check_gpu_versions
from scatter_graph_reference import open_scatter_stage, validate_scatter_arguments
from verify_walking_step import TASK, add_preamble_arguments, capture_candidate, differing_fields


def random_state():
    return random.getstate(), np.random.get_state(), torch.random.get_rng_state(), torch.cuda.get_rng_state()


def restore_random_state(state):
    python, numpy, cpu, cuda = state
    random.setstate(python)
    np.random.set_state(numpy)
    torch.random.set_rng_state(cpu)
    torch.cuda.set_rng_state(cuda)


def paired_call(reference, candidate):
    before = random_state()
    left = reference()
    after = random_state()
    restore_random_state(before)
    right = candidate()
    torch.cuda.synchronize()
    restore_random_state(after)
    return left, right


def require_match(label, left, right):
    different = differing_fields(left, right)
    if different:
        raise ArithmeticError(f"{label}: {different}")


def environment(args):
    config = train.TrainConfig.from_task(TASK)
    config.env.seed = config.agent.seed = args.seed
    config.env.scene.num_envs = args.worlds
    config.env.sim.mujoco.integrator = "euler"
    env = train.ManagerBasedRlEnv(cfg=config.env, device="cuda:0")
    env.sim.wp_model.opt.deterministic = DeterminismType.ALL
    env.sim.create_graph()
    return env, config


def share_realized_parameters(reference, candidate):
    fields = sorted(reference._expanded_fields)
    if set(fields) != candidate._expanded_fields:
        raise RuntimeError("The environments randomize different model fields")
    for name in fields:
        wp.copy(getattr(candidate.wp_model, name), getattr(reference.wp_model, name))
    torch.cuda.synchronize()


def rollouts(left, right, config):
    def wrap(env):
        return train.RslRlVecEnvWrapper(env, clip_actions=config.agent.clip_actions)

    reference, candidate = paired_call(lambda: wrap(left), lambda: wrap(right))
    runner = train.load_runner_cls(TASK) or train.MjlabOnPolicyRunner

    def prepare(env):
        return runner(env, asdict(config.agent), device="cuda:0")

    return paired_call(lambda: prepare(reference), lambda: prepare(candidate))


def begin(runner):
    env = runner.env
    env.episode_length_buf = torch.randint_like(env.episode_length_buf, high=int(env.max_episode_length))
    runner.alg.train_mode()
    return env.get_observations().to(runner.device)


def training_signals(outputs):
    observations, reward, done, extras = outputs
    values = dict(observations) | {"reward": reward, "done": done}
    if "time_outs" in extras:
        values["time_outs"] = extras["time_outs"]
    return values


def network_state(runner):
    return {f"{name}.{key}": value for name in ("actor", "critic")
            for key, value in getattr(runner.alg, name).state_dict().items()}


def transition(reference, candidate, left_obs, right_obs, step):
    left_action, right_action = paired_call(lambda: reference.alg.act(left_obs),
                                            lambda: candidate.alg.act(right_obs))
    require_match(f"Action at step {step}", {"action": left_action}, {"action": right_action})
    left, right = paired_call(lambda: reference.env.step(left_action),
                              lambda: candidate.env.step(right_action))
    require_match(f"Training signals at step {step}", training_signals(left), training_signals(right))
    paired_call(lambda: reference.alg.process_env_step(*left), lambda: candidate.alg.process_env_step(*right))
    return left[0], right[0], int(torch.count_nonzero(left[2]))


def verify_training(reference, candidate, steps, updates, report):
    require_match("Initial networks", network_state(reference), network_state(candidate))
    left, right = paired_call(lambda: begin(reference), lambda: begin(candidate))
    require_match("Initial observations", dict(left), dict(right))
    for update in range(updates):
        with torch.inference_mode():
            for _ in range(steps):
                left, right, resets = transition(reference, candidate, left, right, report["policy_steps"])
                report["resets"] += resets
                report["policy_steps"] += 1
            paired_call(lambda: reference.alg.compute_returns(left), lambda: candidate.alg.compute_returns(right))
        left_losses, right_losses = paired_call(reference.alg.update, candidate.alg.update)
        if left_losses != right_losses:
            raise ArithmeticError(f"PPO losses differ at update {update + 1}: {left_losses} vs {right_losses}")
        require_match(f"Networks at update {update + 1}", network_state(reference), network_state(candidate))
        report["updates"] += 1


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    add_preamble_arguments(parser)
    parser.add_argument("--worlds", type=int, default=1024)
    parser.add_argument("--updates", type=int, default=6)
    parser.add_argument("--seed", type=int, default=42)
    args = parser.parse_args()
    validate_scatter_arguments(parser, args)
    if args.worlds <= 0 or args.updates <= 0:
        parser.error("World and update counts must be positive")
    check_gpu_versions()
    args.output.mkdir()
    train.configure_torch_backends()
    report = dict(task=TASK, seed=args.seed, worlds=args.worlds, packages=GPU_PACKAGES,
                  resets=0, policy_steps=0, updates=0, failure=None)
    with ExitStack() as cleanup:
        reference, config = environment(args)
        cleanup.callback(reference.close)
        candidate, _ = environment(args)
        cleanup.callback(candidate.close)
        share_realized_parameters(reference.sim, candidate.sim)
        binned_apply = None
        if args.binned_apply_cubin is not None:
            for name in ("binned_apply_cubin", "binned_reduce_cubin", "native_scatter",
                         "scatter_radix_cubin", "scatter_counter_cubin"):
                path = getattr(args, name)
                if path is not None:
                    with path.open("rb") as stream:
                        report[f"{name}_sha256"] = file_digest(stream, "sha256").hexdigest()
            with wp.ScopedDevice(candidate.sim.wp_device):
                binned_apply = cleanup.enter_context(
                    closing(open_scatter_stage(args)))
        graph, report["graph"] = capture_candidate(candidate.sim, args, replace_forward=True, binned_apply=binned_apply)
        candidate.sim.step_graph = graph
        left, right = rollouts(reference, candidate, config)
        try:
            verify_training(left, right, config.agent.num_steps_per_env, args.updates, report)
        except ArithmeticError as error:
            report["failure"] = str(error)
    report["transitions"] = report["policy_steps"] * args.worlds
    (args.output / "result.json").write_text(json.dumps(report, indent=2) + "\n")
    if report["failure"]:
        raise SystemExit(report["failure"])


if __name__ == "__main__":
    main()
