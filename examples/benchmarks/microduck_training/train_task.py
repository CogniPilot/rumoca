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


from startup import Startup


class TrainingBudgetReached(Exception):
    """Stop at the end of a completed PPO update."""


def start_from_weights(algorithm, path, result):
    """Warm-start the same two networks without importing code, RNG or optimizer state."""
    import torch

    with path.open("rb") as source:
        result["warm_start_sha256"] = file_digest(source, "sha256").hexdigest()
        source.seek(0)
        state = torch.load(source, map_location="cpu", weights_only=True)
    for key, model in (("actor_state_dict", algorithm.actor), ("critic_state_dict", algorithm.critic)):
        parameters = model.state_dict()
        saved = state[key]
        if parameters.keys() != saved.keys():
            raise ValueError(f"Incompatible {key} in walking checkpoint")
        for name, value in saved.items():
            if (not isinstance(value, torch.Tensor) or value.dtype != parameters[name].dtype
                    or value.shape != parameters[name].shape or not torch.isfinite(value).all()):
                raise ValueError(f"Invalid {key} tensor {name}")
    algorithm.load(state, {"actor": True, "critic": True}, strict=True)


def benchmark_runner(base, result, audit_gradients, record_worlds, record_all_poses, log_dir, seconds, profile, kernel, startup, warm_start=None, capture=None, derivative_kernel=None):
    import torch

    def synchronize():
        if result["device"] == "cuda":
            torch.cuda.synchronize()

    class BenchmarkRunner(base):
        def save(self, path, infos=None):
            super().save(path, infos)
            result.setdefault("checkpoints", {})[Path(path).name] = perf_counter() - self.started

        def learn(self, *args, **kwargs):
            startup.mark("Preparing the training log and replay")
            if warm_start:
                start_from_weights(self.alg, warm_start, result)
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

            # Bound the diagnostic cost even for a full-length reference run.
            # Reuse logging boundaries without introducing a CUDA synchronization.
            boundaries = []

            def observed_log(*log_args, **log_kwargs):
                log(*log_args, **log_kwargs)
                elapsed = perf_counter() - self.started
                if len(boundaries) < 65:
                    boundaries.append(elapsed)
                if archive:
                    archive.publish(log_kwargs["it"], elapsed)
                if seconds is not None and elapsed >= seconds:
                    self.save(log_dir / f"model_{log_kwargs['it']}.pt")
                    self.logger.stop_logging_writer()
                    result["budget_reached"] = True
                    raise TrainingBudgetReached

            self.logger.log = observed_log
            try:
                with ExitStack() as scopes:
                    if capture:
                        from capture_learner import capture_update

                        scopes.enter_context(capture_update(self.alg, result["environments"], capture))
                    if kernel is not None:
                        from implicit_compare import compiled_integration

                        scopes.enter_context(compiled_integration(self.env.unwrapped.sim, kernel))
                    if derivative_kernel is not None:
                        from implicit_derivative import compiled_derivative

                        context = compiled_derivative(self.env.unwrapped.sim, derivative_kernel)
                        result["derivative_assembly"] = scopes.enter_context(context)
                    if profile:
                        from profile_rollout import profile_training

                        scopes.enter_context(profile_training(self, result))
                    self.learn_measured(*args, **kwargs)
            finally:
                self.env.step = step
                self.logger.log = log
                if boundaries:
                    result["first_update_seconds"] = boundaries[0]
                    if len(boundaries) > 1 and len(boundaries) < 65 and "training_wall_seconds" in result:
                        boundaries[-1] = result["training_wall_seconds"]
                    result["warm_update_ns"] = [
                        round(1e9 * (stop - start)) for start, stop in zip(boundaries, boundaries[1:])
                    ]
                if archive:
                    archive.close()
                    result["recorded_worlds"] = archive.count
                    result["recorded_pose_worlds"] = archive.environments if record_all_poses else archive.count
                    result["rollout_capture_seconds"] = archive.capture_seconds

        def learn_until_budget(self, *args, **kwargs):
            synchronize()
            startup.finish(result)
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
    parser.add_argument("--capture-learner", type=Path, help="Save one initial update, outside throughput comparisons")
    parser.add_argument("--warm-start", type=Path)
    kernels = parser.add_mutually_exclusive_group()
    kernels.add_argument("--rumoca-implicit-kernel", type=Path)
    kernels.add_argument("--rumoca-derivative-kernel", type=Path)
    args = parser.parse_args()
    if args.capture_learner and (args.iterations != 1 or args.task != "Mjlab-Velocity-Flat-MicroDuck"
                                 or args.warm_start or args.seconds or args.record_worlds):
        parser.error("the learner capture requires one fresh, unrecorded flat walking update")

    kernel = args.rumoca_implicit_kernel or args.rumoca_derivative_kernel
    if kernel and args.task != "Mjlab-Velocity-Flat-MicroDuck":
        parser.error("generated implicit kernels require the flat MicroDuck task")
    if args.device == "cpu":
        if kernel or args.profile_rollout:
            parser.error("the generated implicit kernel and rollout profiler require CUDA")
        os.environ["CUDA_VISIBLE_DEVICES"] = ""
    else:
        os.environ.setdefault("CUDA_VISIBLE_DEVICES", "0")

    startup = Startup()
    startup.mark("Loading PyTorch")
    import torch
    startup.mark("Loading MJLab and Pollen tasks")
    from mjlab.scripts import train
    from mjlab.tasks.registry import list_tasks

    manifest = json.loads(Path(__file__).with_name("manifest.json").read_text())
    if {name for name in list_tasks() if "MicroDuck" in name} != set(manifest["tasks"]):
        raise ValueError("The installed MicroDuck task registry differs from the benchmark manifest")
    startup.mark("Configuring the training device")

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
    if args.capture_learner:
        result["learner_capture"] = True
    if args.device == "cuda":
        result["gpu"] = torch.cuda.get_device_name(0)
    if args.rumoca_implicit_kernel is not None:
        result["backend"] = "rumoca-implicit-mjlab"
        with args.rumoca_implicit_kernel.open("rb") as source:
            result["rumoca_implicit_sha256"] = file_digest(source, "sha256").hexdigest()
    base = train.load_runner_cls(args.task) or train.MjlabOnPolicyRunner
    if args.rumoca_derivative_kernel is not None:
        result["backend"] = "rumoca-derivative-mjlab"
        with args.rumoca_derivative_kernel.open("rb") as source:
            result["rumoca_derivative_sha256"] = file_digest(source, "sha256").hexdigest()
    runner = benchmark_runner(
        base, result, args.audit_gradients, args.record_worlds or (8 if args.record_all_poses else 0),
        args.record_all_poses, args.log_dir, args.seconds, args.profile_rollout,
        args.rumoca_implicit_kernel, startup, args.warm_start, args.capture_learner, args.rumoca_derivative_kernel,
    )
    train.load_runner_cls = lambda task: runner

    start = perf_counter()
    startup.mark("Starting the Pollen environment")
    with startup:
        startup.observe_environment()
        startup.watch(runner, "__init__", "Initializing the PPO networks")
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
