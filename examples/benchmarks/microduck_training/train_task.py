"""Run one pinned mjlab task and record the PPO training measurements."""

import argparse
from contextlib import ExitStack
from hashlib import file_digest
from importlib.metadata import version
import json
import math
import os
from pathlib import Path
from time import perf_counter, time_ns


class TrainingBudgetReached(Exception):
    """Stop at the end of a completed PPO update."""


def benchmark_runner(base, result, audit_gradients, record_worlds, record_all_poses, log_dir, seconds, profile, kernel):
    import torch

    def synchronize():
        if result["device"] == "cuda":
            torch.cuda.synchronize()

    class BenchmarkRunner(base):
        def save(self, path, infos=None):
            super().save(path, infos)
            result.setdefault("checkpoints", {})[Path(path).name] = perf_counter() - self.started

        def learn(self, *args, **kwargs):
            archive = None
            step = self.env.step
            log = self.logger.log
            if record_worlds:
                from rollout import MJLabRolloutCapture

                archive = MJLabRolloutCapture(
                    self.env, log_dir / "rollout", record_worlds, record_all_poses
                )

                def recorded_step(action):
                    outputs = step(action)
                    archive.record(action, outputs[1], outputs[2])
                    return outputs

                self.env.step = recorded_step

            def observed_log(*log_args, **log_kwargs):
                log(*log_args, **log_kwargs)
                elapsed = perf_counter() - self.started
                if archive:
                    archive.publish(log_kwargs["it"], elapsed)
                if seconds is not None and elapsed >= seconds:
                    self.save(log_dir / f"model_{log_kwargs['it']}.pt")
                    self.logger.stop_logging_writer()
                    result["budget_reached"] = True
                    raise TrainingBudgetReached

            if archive or seconds is not None:
                self.logger.log = observed_log
            try:
                with ExitStack() as scopes:
                    if kernel is not None:
                        from implicit_compare import compiled_integration

                        scopes.enter_context(compiled_integration(self.env.unwrapped.sim, kernel))
                    if profile:
                        from profile_rollout import profile_training

                        scopes.enter_context(profile_training(self, result))
                    self.learn_measured(*args, **kwargs)
            finally:
                self.env.step = step
                self.logger.log = log
                if archive:
                    archive.close()
                    result["recorded_worlds"] = archive.count
                    result["recorded_pose_worlds"] = archive.environments if record_all_poses else archive.count
                    result["rollout_capture_seconds"] = archive.capture_seconds

        def learn_until_budget(self, *args, **kwargs):
            synchronize()
            self.started = perf_counter()
            result["training_started_unix_ns"] = time_ns()
            try:
                super().learn(*args, **kwargs)
            except TrainingBudgetReached:
                pass
            synchronize()
            result["training_wall_seconds"] = perf_counter() - self.started

        def learn_measured(self, *args, **kwargs):
            if not audit_gradients:
                self.learn_until_budget(*args, **kwargs)
                return
            networks = {"actor": self.alg.actor, "critic": self.alg.critic}
            parameters = {name: list(net.parameters()) for name, net in networks.items()}
            initial = {
                name: [value.detach().clone() for value in values]
                for name, values in parameters.items()
            }
            gradient_max = {}

            def audit_first_step(optimizer, args, kwargs):
                del optimizer, args, kwargs
                for name, values in parameters.items():
                    gradients = [value.grad.detach() for value in values if value.grad is not None]
                    if not gradients:
                        raise RuntimeError(f"{name} has no gradients")
                    maximum = max(float(gradient.abs().max()) for gradient in gradients)
                    if maximum <= 0 or any(not bool(gradient.isfinite().all()) for gradient in gradients):
                        raise RuntimeError(f"{name} has invalid gradients")
                    gradient_max[name] = maximum
                hook.remove()

            hook = self.alg.optimizer.register_step_pre_hook(audit_first_step)
            self.learn_until_budget(*args, **kwargs)
            for name, before in initial.items():
                if name not in gradient_max or not any(
                    not torch.equal(old, new) for old, new in zip(before, parameters[name], strict=True)
                ):
                    raise RuntimeError(f"{name} did not complete an optimizer update")
            result["gradient_max"] = gradient_max

    return BenchmarkRunner


def training_metrics(log_dir, iterations, budget_reached):
    from tensorboard.backend.event_processing.event_accumulator import EventAccumulator

    events = EventAccumulator(str(log_dir), size_guidance={"scalars": 0})
    events.Reload()

    def values(tag):
        samples = events.Scalars(tag)
        if any(not math.isfinite(sample.value) for sample in samples):
            raise RuntimeError(f"Nonfinite training metric in {tag}")
        return [sample.value for sample in samples]

    collection = values("Perf/collection_time")
    learning = values("Perf/learning_time")
    if (
        not collection or len(collection) != len(learning) or len(collection) > iterations
        or (len(collection) != iterations and not budget_reached)
    ):
        raise RuntimeError("Training did not report the requested number of PPO updates")
    tags = events.Tags()["scalars"]
    losses = {tag: values(tag)[-1] for tag in tags if tag.startswith("Loss/")}
    reward = values("Train/mean_reward") if "Train/mean_reward" in tags else []
    return {
        "iterations": len(collection),
        "collection_seconds": sum(collection),
        "learning_seconds": sum(learning),
        "last_training_mean_reward": reward[-1] if reward else None,
        "last_losses": losses,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("task")
    parser.add_argument("log_dir", type=Path)
    parser.add_argument("--environments", type=int, required=True)
    parser.add_argument("--iterations", type=int)
    parser.add_argument("--seconds", type=float)
    parser.add_argument("--seed", type=int, required=True)
    parser.add_argument("--device", choices=("cpu", "cuda"), default="cuda")
    parser.add_argument("--audit-gradients", action="store_true")
    parser.add_argument("--record-worlds", type=int, default=0)
    parser.add_argument("--record-all-poses", action="store_true")
    parser.add_argument("--profile-rollout", action="store_true")
    parser.add_argument("--rumoca-implicit-kernel", type=Path)
    args = parser.parse_args()

    if args.device == "cpu":
        if args.rumoca_implicit_kernel or args.profile_rollout:
            parser.error("the generated implicit kernel and rollout profiler require CUDA")
        os.environ["CUDA_VISIBLE_DEVICES"] = ""
    else:
        os.environ.setdefault("CUDA_VISIBLE_DEVICES", "0")

    import torch
    from mjlab.scripts import train

    if args.device == "cuda" and not torch.cuda.is_available():
        raise RuntimeError("CUDA was selected and no visible CUDA device is available")
    config = train.TrainConfig.from_task(args.task)
    config.agent.seed = args.seed
    config.agent.logger = "tensorboard"
    config.env.scene.num_envs = args.environments
    if args.iterations is not None:
        config.agent.max_iterations = args.iterations

    iterations = config.agent.max_iterations
    result = {
        "task": args.task,
        "backend": "mujoco-warp",
        "device": args.device,
        "mujoco_version": version("mujoco"),
        "mujoco_warp_version": version("mujoco-warp"),
        "warp_version": version("warp-lang"),
        "seed": args.seed,
        "environments": args.environments,
        "training_budget_seconds": args.seconds,
    }
    if args.device == "cuda":
        result["gpu"] = torch.cuda.get_device_name(0)
    if args.rumoca_implicit_kernel is not None:
        result["backend"] = "rumoca-implicit-mjlab"
        with args.rumoca_implicit_kernel.open("rb") as source:
            result["rumoca_implicit_sha256"] = file_digest(source, "sha256").hexdigest()
    base = train.load_runner_cls(args.task) or train.MjlabOnPolicyRunner
    runner = benchmark_runner(
        base, result, args.audit_gradients, args.record_worlds or (8 if args.record_all_poses else 0),
        args.record_all_poses, args.log_dir, args.seconds, args.profile_rollout,
        args.rumoca_implicit_kernel,
    )
    train.load_runner_cls = lambda task: runner

    start = perf_counter()
    train.run_train(args.task, config, args.log_dir)
    if args.device == "cuda":
        torch.cuda.synchronize()
    result["environment_setup_and_training_seconds"] = perf_counter() - start
    result.update(training_metrics(args.log_dir, iterations, result.get("budget_reached", False)))
    for kind in ("env", "agent"):
        with (args.log_dir / "params" / f"{kind}.yaml").open("rb") as source:
            result[f"{kind}_config_sha256"] = file_digest(source, "sha256").hexdigest()
    result["transitions"] = result["iterations"] * args.environments * config.agent.num_steps_per_env
    result["transitions_per_wall_second"] = result["transitions"] / result["training_wall_seconds"]
    (args.log_dir / "metrics.json").write_text(json.dumps(result, indent=2, allow_nan=False) + "\n")


if __name__ == "__main__":
    main()
