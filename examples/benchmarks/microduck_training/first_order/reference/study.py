# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Run the MicroDuck task through the pinned, unmodified ∇PO trainer or dump parity inputs."""

import argparse
from pathlib import Path

import fixture


def resolve(args):
    from nablapo.config import resolve
    overrides = [f"learner.num_envs={args.worlds}", f"learner.targets.batch={8 * args.worlds}",
                 f"run.seed={args.seed}", f"run.updates={args.updates}"]
    return resolve(Path(__file__).with_name("walking.toml"), overrides, extensions=False)


def training_receipt(cfg, out):
    import hashlib
    from nablapo.core import checkpoint
    budget = cfg.run.updates
    policy = out / "ckpt" / f"actor_{budget:06d}.npz"
    header = checkpoint.read_meta(out / "ckpt" / f"full_{budget:06d}.npz")
    if int((out / "DONE").read_text()) != budget or (out / "HALTED").exists():
        raise ValueError("incomplete trainer run")
    fixture.dump(out / "training.json", dict(seed=cfg.run.seed, worlds=cfg.learner.num_envs,
                 horizon=cfg.learner.window.horizon, updates=header["update"], transitions=header["env_steps"],
                 wall_s=header["wall_s"], policy_sha256=hashlib.sha256(policy.read_bytes()).hexdigest()))


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("mode", choices=("projection", "train", "initial", "update", "evaluate"))
    p.add_argument("--engine", type=Path, required=True)
    p.add_argument("--po", type=Path, required=True)
    p.add_argument("--out", type=Path, required=True)
    p.add_argument("--seed", type=int, default=0)
    p.add_argument("--worlds", type=int, default=512)
    p.add_argument("--updates", type=int, default=600)
    p.add_argument("--policy", type=Path, help="actor JSON or NablaPO checkpoint for evaluation")
    args = p.parse_args()
    if (args.mode == "evaluate") != (args.policy is not None):
        p.error("only the evaluate command accepts and requires --policy")
    if not 0 <= args.seed < 2**32 or min(args.updates, args.worlds) <= 0:
        p.error("invalid seed, world count or update budget")
    if args.mode == "update" and args.updates != 1:
        p.error("one-update verification requires --updates 1")
    packages = fixture.packages(fixture.checkout(args.po, fixture.PO))
    model = fixture.load(args.engine)
    import jax
    import walking
    from nablapo.config import write_record
    from nablapo.core.trainer import Trainer, jax_setup

    jax_setup()
    if jax.config.x64_enabled:
        p.error("the benchmark requires JAX float32 defaults")
    cls = walking.register(model)
    res = resolve(args)
    task = cls(res.config.task)
    devices = jax.local_devices()
    if args.mode != "initial" and (len(devices) != 1 or devices[0].platform != "gpu"):
        p.error("select exactly one GPU")
    args.out.mkdir(parents=True, exist_ok=False)
    write_record(res, args.out)
    fixture.dump(args.out / "provenance.json", dict(po=fixture.PO, engine=fixture.ENGINE,
                 assets=model[-1], device=devices[0].device_kind, jax=jax.__version__,
                 packages=packages, mode=args.mode))
    if args.mode == "projection":
        from projection import capture
        result = capture(task.make_env(), args.seed)
        fixture.dump(args.out / "projection.json", result)
    elif args.mode == "evaluate":
        from evaluate import evaluate
        evaluate(res.config, task.make_env(), args.policy, args.out, model)
    elif args.mode == "initial":
        from replay import initial
        fixture.dump(args.out / "initial.json", initial(res.config, model))
    else:
        Trainer(res.config, task, args.out, log=lambda s: print(s, flush=True)).run()
        training_receipt(res.config, args.out)
        if args.mode == "update":
            from learner import capture
            capture(res.config, task.make_env(), model, args.out)
    if args.mode != "initial":
        fixture.dump(args.out / "engine.json", fixture.engine_record())


if __name__ == "__main__":
    main()
