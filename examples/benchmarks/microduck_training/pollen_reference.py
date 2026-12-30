"""Run the released MicroDuck walking task in the external MJLab reference."""

# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

import argparse
import math
import os
from contextlib import ExitStack
from dataclasses import asdict
from importlib.metadata import version
from pathlib import Path
from struct import pack
from time import perf_counter

import mujoco
import mujoco_warp
import torch
import warp
import yaml
from mjlab.scripts import train
import mjlab_microduck

TASK = "Mjlab-Velocity2-Rough-Backlash-MicroDuck"


def release_config(args, *, original=False):
    versions = (mujoco.mj_versionString(), mujoco_warp.__version__, warp.__version__,
                version("mjlab"), version("rsl-rl-lib"))
    physics = ("3.10.0", "3.8.1", "1.12.0") if original else ("4.1.0", "4.1.0", "1.20.1")
    if versions != (*physics, "1.3.0", "5.0.1"):
        raise RuntimeError(f"Unexpected physics or training versions {versions}")
    if not Path(mjlab_microduck.__file__).resolve().is_relative_to(Path(os.environ["POLLEN_SRC"])):
        raise RuntimeError("The installed task shadowed the release checkout")
    config = train.TrainConfig.from_task(TASK)
    recorded = yaml.safe_load((args.bundle / "wandb_config.yaml").read_text())
    reference = recorded["train_cfg"]["value"]
    config.agent.max_iterations = reference["max_iterations"]
    config.env.seed = config.agent.seed
    config.env.scene.num_envs = args.worlds

    def validate(actual, expected, path):
        # PyYAML treats the recorded scientific literal 1e-08 as text.
        if isinstance(actual, float) and isinstance(expected, str):
            expected = float(expected)
        if isinstance(expected, dict):
            for key, value in expected.items():
                validate(actual.get(key), value, f"{path}.{key}")
        elif isinstance(expected, list):
            if list(actual) != expected:
                raise RuntimeError(f"Release mismatch at {path}: {actual} vs {expected}")
        elif actual != expected:
            raise RuntimeError(f"Release mismatch at {path}: {actual} vs {expected}")

    agent = asdict(config.agent)
    for key in ("actor", "critic", "algorithm", "obs_groups", "clip_actions", "seed",
                "num_steps_per_env", "save_interval", "resume", "max_iterations"):
        validate(agent[key], reference[key], key)
    env = recorded["env_cfg"]["value"]
    validate(config.env.decimation, env["decimation"], "decimation")
    validate(asdict(config.env.sim), env["sim"], "sim")
    print(f"MicroDuck {TASK}, MuJoCo {versions[0]}, MuJoCo Warp {versions[1]}, "
          f"Warp {versions[2]}, MJLab {versions[3]}, RSL-RL {versions[4]}")
    return config


def restore(runner, bundle):
    checkpoint = torch.load(bundle / "model_3750.pt", map_location="cpu", weights_only=True)
    if checkpoint["iter"] != 3750 or not runner.alg.load(checkpoint, load_cfg=None, strict=True):
        raise RuntimeError("Failed to restore the Pollen actor, critic and optimizer")
    runner.current_learning_iteration = checkpoint["iter"]
    runner.env.unwrapped.common_step_counter = checkpoint["infos"]["env_state"]["common_step_counter"]
    for name, width, outputs in (("actor", 61, 14), ("critic", 76, 1)):
        model = getattr(runner.alg, name)
        if (model.mlp[0].in_features, model.mlp[-1].out_features) != (width, outputs):
            raise RuntimeError(f"Wrong {name} topology")
        for key, value in model.state_dict().items():
            if not torch.equal(value.cpu(), checkpoint[f"{name}_state_dict"][key]):
                raise RuntimeError(f"Failed to restore {name}.{key}")


def steps(learner):
    values = {int(state["step"].item()) for state in learner.optimizer.state.values()}
    if len(values) != 1:
        raise RuntimeError("Inconsistent Adam step counts")
    return values.pop()


def capture_start(learner, capture, root):
    from policy_capture import save_floats, snapshot

    initial = root / "initial"
    initial.mkdir()
    (initial / "steps.bin").write_bytes(pack("<Q", steps(learner)))
    for name, calls in (("actor", capture.actor), ("critic", capture.critic)):
        (initial / f"{name}_count.bin").write_bytes(pack("<q", calls.initial_count))
        state = {f"{name}_{k}": v for k, v in calls.initial_stats.items()}
        for key, param in calls.parameters.items():
            moments = learner.optimizer.state[param]
            state[f"{name}_first_{key}"] = snapshot(moments["exp_avg"], param.shape)
            state[f"{name}_second_{key}"] = snapshot(moments["exp_avg_sq"], param.shape)
        save_floats(initial, state)


def run(args, config, env):
    sim = env.unwrapped.sim
    if not sim.use_cuda_graph or sim.wp_model.opt.deterministic != mujoco_warp.DeterminismType.NONE:
        raise RuntimeError("Expected the default Warp CUDA deployment")
    runner = train.load_runner_cls(TASK)(env, asdict(config.agent), log_dir=None, device="cuda:0")
    restore(runner, args.bundle)
    learner = runner.alg
    before = {name: [p.detach().clone() for p in getattr(learner, name).parameters()]
              for name in ("actor", "critic")}
    initial_steps = steps(learner)
    start = env.unwrapped.common_step_counter
    losses = []
    times = []

    def record(**kw):
        torch.cuda.synchronize()
        times.append(perf_counter())
        losses.append(kw["loss_dict"])

    runner.logger.log = record
    with ExitStack() as stack:
        if args.capture:
            from policy_capture import PolicyCapture
            groups = (("actor", 61), ("critic", 76))
            capture = stack.enter_context(PolicyCapture(args.worlds, groups, actions=14))
            capture.attach(learner, resumed=True)
            capture_start(learner, capture, args.output)
        torch.cuda.synchronize()
        begin = perf_counter()
        runner.learn(num_learning_iterations=args.updates, init_at_random_ep_len=True)
    if len(losses) != args.updates or not all(math.isfinite(v) for row in losses for v in row.values()):
        raise RuntimeError("Missing or nonfinite PPO losses")
    decisions = env.unwrapped.common_step_counter - start
    adam = steps(learner) - initial_steps
    if decisions != args.updates * 24 or adam != args.updates * 20:
        raise RuntimeError(f"Unexpected PPO schedule: {decisions} decisions, {adam} Adam steps")
    for name, previous in before.items():
        current = list(getattr(learner, name).parameters())
        if not all(p.isfinite().all() for p in current) or not any(
                not torch.equal(a, b) for a, b in zip(previous, current, strict=True)):
            raise RuntimeError(f"Invalid {name} update")
    print(f"{args.worlds} worlds × {decisions} decisions, {adam} Adam steps, final losses {losses[-1]}")
    if args.capture:
        capture.write(args.output)
        (args.output / "pollen_3750.txt").write_text("4.1.0\n")
    else:
        elapsed = times[-1] - begin
        rate = args.worlds * decisions / elapsed
        print(f"Pollen 3750, rollout + PPO including first update, {elapsed:.6f} s, "
              f"{rate:.2f} aggregate policy transitions/s")
        if len(times) > 1:
            warm = args.worlds * (decisions - 24) / (times[-1] - times[0])
            print(f"Excluding first update, {warm:.2f} aggregate policy transitions/s")
        (args.output / "training.bin").write_bytes(pack("<IIId", args.worlds, decisions, adam, elapsed))
        (args.output / "elapsed.bin").write_bytes(pack(f"<{len(times)}d", *(t - begin for t in times)))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--bundle", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--worlds", type=int, required=True)
    parser.add_argument("--updates", type=int, required=True)
    parser.add_argument("--capture", action="store_true")
    args = parser.parse_args()
    train.configure_torch_backends()
    config = release_config(args)
    base = train.ManagerBasedRlEnv(cfg=config.env, device="cuda:0")
    try:
        run(args, config, train.RslRlVecEnvWrapper(base, clip_actions=config.agent.clip_actions))
    finally:
        base.close()


if __name__ == "__main__":
    main()
