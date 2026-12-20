"""Measure the pinned MJLab trainer's CPU and CUDA stream timings."""

from collections import defaultdict
from contextlib import ExitStack, contextmanager
from functools import wraps
from time import perf_counter
from unittest.mock import patch

import torch


@contextmanager
def profile_training(runner, result):
    env = runner.env.unwrapped
    targets = [
        ("environment_step", runner.env, "step"),
        ("physics_step", env.sim, "step"),
        ("physics_forward", env.sim, "forward"),
        ("physics_sense", env.sim, "sense"),
        ("physics_reset", env.sim, "reset"),
        ("actuator_and_scene_write", env.scene, "write_data_to_sim"),
        ("action_processing", env.action_manager, "process_action"),
        ("apply_action", env.action_manager, "apply_action"),
        ("rewards", env.reward_manager, "compute"),
        ("terminations", env.termination_manager, "compute"),
        ("observations", env.observation_manager, "compute"),
        ("commands", env.command_manager, "compute"),
        ("events", env.event_manager, "apply"),
        ("policy_inference", runner.alg, "act"),
        ("store_transition", runner.alg, "process_env_step"),
        ("rollout_logging", runner.logger, "process_env_step"),
        ("ppo_returns", runner.alg, "compute_returns"),
        ("ppo_update", runner.alg, "update"),
        ("torch_backward", torch.autograd, "backward"),
        ("optimizer_step", runner.alg.optimizer, "step"),
    ]
    events = defaultdict(list)

    def timed(label, function):
        @wraps(function)
        def invoke(*args, **kwargs):
            start, end = torch.cuda.Event(enable_timing=True), torch.cuda.Event(enable_timing=True)
            with torch.cuda.nvtx.range(label):
                start.record()
                clock = perf_counter()
                value = function(*args, **kwargs)
                cpu_seconds = perf_counter() - clock
                end.record()
            events[label].append((cpu_seconds, start, end))
            return value

        return invoke

    with ExitStack() as stack:
        for label, owner, name in targets:
            stack.enter_context(patch.object(owner, name, timed(label, getattr(owner, name))))
        with torch.cuda.nvtx.range("MicroDuck PPO training"):
            yield
    torch.cuda.synchronize()
    result["rollout_profile"] = {
        label: {
            "calls": len(samples),
            "host_seconds": sum(cpu for cpu, _, _ in samples),
            "cuda_stream_seconds": sum(start.elapsed_time(end) for _, start, end in samples) / 1000,
        }
        for label, samples in events.items()
    }
