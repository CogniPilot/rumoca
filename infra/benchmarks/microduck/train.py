# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Train Pollen's flat task with the Rumoca CUDA plant and resident PPO learner.

Pollen owns the command, BAM motor, sensing context, episode and reward APIs.
The native driver advances the mechanics and updates the actor and critic.
Run each experiment in a new process with a fresh output directory.
"""

import argparse
from contextlib import ExitStack
import ctypes as ct
from importlib.metadata import version
import json
from pathlib import Path
from time import perf_counter
from unittest.mock import patch

import torch
import warp as wp

from rollout import MJLabRolloutCapture
from training_scene import start


CALLBACK = ct.CFUNCTYPE(ct.c_int, ct.c_void_p, ct.c_char_p)


def library(path):
    lib = ct.CDLL(str(path.resolve()))
    lib.rumoca_pollen_train.argtypes = [ct.c_char_p, ct.c_void_p, CALLBACK]
    lib.rumoca_pollen_train.restype = ct.c_int
    lib.rumoca_pollen_tick.argtypes = [ct.c_void_p, ct.c_uint]
    lib.rumoca_pollen_tick.restype = ct.c_int
    return lib


def view(ptr, *shape):
    if not ptr or ptr % 4:
        raise ValueError("Invalid CUDA buffer")
    return wp.to_torch(wp.array(ptr=ptr, dtype=wp.float32, device="cuda:0", shape=shape))


def mapped(fields, key, tensor, n):
    # The host may only borrow the exact storage allocated by the native plant.
    widths = dict(body_mass=18, body_subtreemass=18, body_inertia=54, body_iquat=72,
                  body_ipos=54, body_invweight0=36, dof_armature=21, dof_invweight0=21,
                  geom_friction=219, dof_frictionloss=21, dof_damping=21, ctrl=15, qpos=22,
                  qvel=21, qacc_warmstart=21, xpos=54, xquat=72, cvel=108, site_xpos=21,
                  site_xmat=63, sensordata=28, actor=65, critic=80)
    if (tensor.device != torch.device("cuda:0") or tensor.dtype != torch.float32
            or tensor.shape[0] != n or tensor.numel() != n * widths[key]):
        raise ValueError(f"Unexpected Pollen buffer {key} with shape {tuple(tensor.shape)}")
    return view(fields[key], *tensor.shape)


class Plant:
    """Bind resident buffers to the upstream scene without host state transfers."""

    def __init__(self, vec, fields, tick):
        env = vec.unwrapped
        sim = env.sim
        n = vec.num_envs
        self.handle = None
        self.tick = tick
        self.ticks = self.refreshes = 0
        self.data = sim.data
        self.advanced = view(fields["advanced"], n, 129 + fields["row_capacity"])
        self.peak_rows = torch.zeros((), device=vec.device)
        self.smooth = view(fields["smooth"], n, 219)
        self.spatial = view(fields["spatial"], n, 21, 26)
        self.inputs, self.state, self.results = [], [], []
        servo, = env.scene["robot"].actuators
        for name in fields["model"]:
            src = servo._as_tensor(getattr(sim.wp_model, name))
            self.inputs.append((mapped(fields["model"], name, src, n), src))
        for name in fields["state"]:
            src = getattr(self.data, name)
            native = mapped(fields["state"], name, src, n)
            self.inputs.append((native, src))
            if name != "ctrl":
                self.state.append((src, native))
        for name in fields["output"]:
            dest = getattr(self.data, name)
            if name.startswith("site_"):
                dest = dest[:, -7:]
            self.results.append((dest, mapped(fields["output"], name, dest, n)))
        # BAM subtracts each motor's dry friction from the total joint
        # reaction. Preserve the initial solver's DOF order in this interface.
        efc = sim.wp_data.efc
        self.ids = servo._as_tensor(efc.id)
        self.types = servo._as_tensor(efc.type)
        self.forces = servo._as_tensor(efc.force)
        self.friction_kind = self.types[:, :15].clone()
        self.order = self.ids[:, :15].clone()
        self.indices = self.order.long() - 6
        if not torch.all(self.indices.sort(dim=1).values == torch.arange(15, device=vec.device)):
            raise ValueError("Expected the 15 dry-friction constraints first")

    def advance(self, refresh):
        if not self.handle or torch.cuda.current_stream().cuda_stream != 0:
            raise RuntimeError("Plant invoked outside a synchronized training decision")
        for dest, source in self.inputs:
            dest.copy_(source)
        if self.tick(self.handle, int(refresh)):
            raise RuntimeError("Rumoca CUDA step failed")
        d = self.data
        a = self.advanced
        torch.maximum(self.peak_rows, a[:, -1].max(), out=self.peak_rows)
        if not refresh:
            for dest, source in self.state:
                dest.copy_(source)
            d.time.add_(0.005)
            self.ticks += 1
        else:
            self.refreshes += 1
        for dest, source in self.results:
            dest.copy_(source)
        d.xipos[:, 1:].copy_(self.spatial[:, :17, 6:9])
        d.subtree_com[:, 1:].copy_(self.spatial[:, :17, 13:16])
        d.qfrc_bias.copy_(self.smooth[:, 156:177])
        d.qfrc_actuator.copy_(self.smooth[:, 177:198])
        d.qfrc_smooth.copy_(self.smooth[:, 198:219])
        d.qacc_smooth.copy_(a[:, :21])
        d.qacc.copy_(a[:, 21:42])
        d.qfrc_constraint.copy_(a[:, 42:63])
        # Only the dry rows are consumed by the upstream motor, the
        # compiled sensor kernel already decoded the contact constraints.
        d.nefc.fill_(15)
        self.ids[:, :15].copy_(self.order)
        self.types[:, :15].copy_(self.friction_kind)
        self.forces[:, :15].copy_(a[:, 63:78].gather(1, self.indices))


class Training:
    layout = (15, 65, 80)

    def __init__(self, vec, obs, lib, args):
        self.vec, self.obs, self.lib, self.args = vec, obs, lib, args
        self.plant = self.failure = None
        self.archive = None
        self.steps = 0
        self.results = (args.output / "metrics.jsonl").open("x")
        self.views = {}

    def bind(self, fields):
        self.plant = Plant(self.vec, fields, self.lib.rumoca_pollen_tick)
        for name in ("actor", "critic"):
            mapped(fields, name, self.obs[name], self.vec.num_envs).copy_(self.obs[name])
        if self.args.record_worlds:
            self.archive = MJLabRolloutCapture(self.vec, self.args.output / "rollouts",
                                               self.args.record_worlds, False, backend="rumoca-cuda")
        self.started = perf_counter()
        print("Training with Rumoca CUDA physics and PPO", flush=True)

    def step(self, ptr, fields):
        n = self.vec.num_envs
        i = fields["index"]
        if i != self.steps % 24:
            raise RuntimeError("PPO decision sequence mismatch")
        keys = ("action", "actor", "critic", "reward", "done", "timeout")
        addresses = tuple(fields[key] for key in keys)
        if i not in self.views:
            arrays = [view(p, n, width) for p, width in zip(addresses, (*self.layout, 1, 1, 1), strict=True)]
            self.views[i] = addresses, arrays
        stored, arrays = self.views[i]
        if stored != addresses:
            raise RuntimeError("Resident learner moved a tensor")
        action, actor, critic, reward, done, timeout = arrays
        if self.plant:
            self.plant.handle = ptr
        try:
            obs, rewards, dones, info = self.vec.step(action)
        finally:
            if self.plant:
                self.plant.handle = None
        actor.copy_(obs["actor"])
        critic.copy_(obs["critic"])
        reward[:, 0].copy_(rewards)
        done[:, 0].copy_(dones)
        timeout[:, 0].copy_(info["time_outs"])
        if self.archive:
            self.archive.record(action, rewards, dones)
        self.steps += 1

    def report(self, result):
        elapsed = perf_counter() - self.started
        if self.plant:
            if self.plant.ticks != 4*self.steps or self.plant.refreshes != self.steps:
                raise RuntimeError("Unexpected plant call count")
            result.update(peak_rows=int(self.plant.peak_rows), ticks=self.plant.ticks,
                          refreshes=self.plant.refreshes)
        result.update(elapsed=elapsed, steps=self.steps*self.vec.num_envs)
        if result["update"] != self.args.start_update + self.steps // 24:
            raise RuntimeError("Unexpected learner update number")
        if self.archive:
            self.archive.publish(self.steps // 24 - 1, elapsed)
        line = json.dumps(result, allow_nan=False)
        print(line, file=self.results, flush=True)
        print(line, flush=True)

    def dispatch(self, ptr, payload):
        try:
            fields = json.loads(payload)
            if fields["event"] == "bind":
                self.bind(fields)
            elif fields["event"] == "act":
                self.step(ptr, fields)
            elif fields["event"] == "report":
                self.report(dict(fields["report"], collection_seconds=fields["collection_seconds"],
                                 learning_seconds=fields["learning_seconds"]))
            else:
                raise ValueError("Unknown trainer event")
            return 0
        except BaseException as error:
            self.failure = error
            return -1

    def close(self):
        self.views.clear()
        self.plant = None
        self.results.close()
        if self.archive:
            self.archive.close()


@torch.inference_mode()
def run(args):
    args.output.mkdir(parents=True)
    options = {k: v for k, v in vars(args).items() if k not in ("library", "record_worlds", "start_update")}
    options.update(initial=args.output / "initial")
    metadata = dict(**options, gpu=torch.cuda.get_device_name(0), task="Mjlab-Velocity-Flat-MicroDuck",
                    start_update=args.start_update, record_worlds=args.record_worlds,
                    packages={k: version(k) for k in ("mjlab", "rsl-rl-lib", "mujoco-warp", "warp-lang", "mujoco", "torch")})
    (args.output / "run.json").write_text(json.dumps(metadata, indent=2, default=str) + "\n")
    lib = library(args.library)
    print(f"Initializing {args.worlds} Pollen flat worlds", flush=True)
    vec, obs = start(options["initial"], args.worlds, args.seed)
    vec.unwrapped.common_step_counter = args.start_update * 24
    trainer = Training(vec, obs, lib, args)
    options["physics"] = {"compiled": options["physics"]}
    try:
        execute(trainer, options, native_physics=True)
    finally:
        vec.close()


def execute(trainer, options, *, native_physics):
    sim = trainer.vec.unwrapped.sim
    try:
        # Borrow the PyTorch context through a retained explicit stream.
        # The resident learner uses its default stream, so keep the upstream
        # sensor and reset kernels on that stream throughout the rollout.
        owner = torch.cuda.Stream()
        torch.cuda.synchronize()
        stream = wp.stream_from_torch(torch.cuda.default_stream())
        with wp.ScopedStream(stream), ExitStack() as stack:
            if native_physics:
                stack.enter_context(patch.object(sim, "step", lambda: trainer.plant.advance(False)))
                stack.enter_context(patch.object(sim, "forward", lambda: trainer.plant.advance(True)))
            rc = trainer.lib.rumoca_pollen_train(json.dumps(options, default=str).encode(),
                                                 owner.cuda_stream, CALLBACK(trainer.dispatch))
        if trainer.failure:
            raise trainer.failure
        expected = options["decisions"] if "evaluation" in options else 24 * options["updates"]
        if rc or trainer.steps != expected:
            raise RuntimeError("Incomplete native run")
    finally:
        trainer.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("library", "physics", "learner", "blas", "output"):
        parser.add_argument(key, type=Path)
    parser.add_argument("--worlds", type=int, default=64)
    parser.add_argument("--updates", type=int, default=5)
    parser.add_argument("--seed", type=int, default=42)
    parser.add_argument("--resume", type=Path,
                        help="Native checkpoint directory. Run --updates additional updates on fresh worlds.")
    parser.add_argument("--save-interval", type=int, default=250)
    parser.add_argument("--record-worlds", type=int, default=0)
    args = parser.parse_args()
    if not (1 <= args.worlds <= 8192 and 1 <= args.updates <= 50000 and 0 <= args.seed < 2**32
            and 0 <= args.record_worlds <= args.worlds and args.save_interval > 0):
        parser.error("Invalid world count, budget, seed or checkpoint interval")
    args.start_update = 0
    if args.resume:
        meta = json.loads((args.resume / "learner.json").read_text())
        if (meta["shape"] != [args.worlds, 65, 80, 15] or meta["seed"] != args.seed
                or type(meta["update"]) is not int or not 0 < meta["update"] < 50000):
            parser.error("Expected a Pollen checkpoint with the same worlds and seed")
        args.start_update = meta["update"]
    run(args)


if __name__ == "__main__":
    main()
