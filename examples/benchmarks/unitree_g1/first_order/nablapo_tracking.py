# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""NablaMimic comparison adapter. Only the physics operator changes.

Training calls a Rust CUDA session for the forward interval and its implicit
pullback. The upstream policy, reference clips, stochastic schedule and
full-clip evaluator are identical between the two arms.
"""

import ctypes as ct
from functools import partial
import hashlib
from pathlib import Path
import sys
from time import perf_counter_ns
from types import SimpleNamespace

import jax
import jax.numpy as jnp
from jax.ad_checkpoint import checkpoint_name
from jax.experimental.buffer_callback import buffer_callback
import numpy as np
from nablapo.physics import engine
from nablapo_native import Region, region

Q, V, U, BODIES = 36, 35, 29, 31
STATE = Q + V
MOTION = (Q, 3 * BODIES, 4 * BODIES, 6 * BODIES, 3 * BODIES)
WIDTHS = (Q, V, V, U, 1, 3)


def load(path):
    lib = ct.CDLL(str(path))
    lib.rumoca_tracking_checkpoint_words.restype = ct.c_size_t
    lib.rumoca_tracking_open.argtypes = [ct.c_char_p, ct.c_size_t, ct.c_uint32]
    lib.rumoca_tracking_open.restype = ct.c_void_p
    lib.rumoca_tracking_submit.argtypes = [
        ct.c_void_p, ct.c_void_p, ct.c_uint32, ct.POINTER(Region), ct.c_size_t,
    ]
    lib.rumoca_tracking_submit.restype = ct.c_int
    lib.rumoca_tracking_close.argtypes = [ct.c_void_p, ct.POINTER(ct.c_uint64)]
    lib.rumoca_tracking_close.restype = ct.c_int
    return lib


class Session:
    def __init__(self, lib, module, n, mode=1):
        self.n = n
        self.lib = lib
        self.ptr = lib.rumoca_tracking_open(bytes(module), n, mode)
        if not self.ptr:
            raise RuntimeError("could not open tracking session")

    def submit(self, reverse, ctx, outputs, *args):
        ports = (Region * 5)(*(region(b) for b in (*args, *outputs)))
        if self.lib.rumoca_tracking_submit(self.ptr, ctx.stream, reverse, ports, len(ports)):
            raise RuntimeError("failed tracking submission")

    def close(self):
        counts = (ct.c_uint64 * 2)()
        ptr, self.ptr = self.ptr, None
        if self.lib.rumoca_tracking_close(ptr, counts):
            raise RuntimeError("tracking session failed end-of-stream status check")
        return tuple(counts)


def recorder(session):
    n = session.n
    words = session.lib.rumoca_tracking_checkpoint_words()
    outputs = (
        jax.ShapeDtypeStruct((n, STATE + V + 3 + V), jnp.float32),
        jax.ShapeDtypeStruct((n, sum(MOTION)), jnp.float32),
        jax.ShapeDtypeStruct((n,), jnp.uint32),
        jax.ShapeDtypeStruct((n * words,), jnp.uint32),
    )
    return buffer_callback(partial(session.submit, 0), outputs)


def operator(session, *, replay=False):
    n = session.n
    call = recorder(session)
    result = jax.ShapeDtypeStruct((n, STATE + U), jnp.float32)
    pullback = buffer_callback(partial(session.submit, 2 if replay else 1), (result,))

    def forward(q, v, warm, u, friction, com):
        inputs = (q, v, warm, u, friction[:, None], com)
        if any(x.shape != (n, w) or x.dtype != jnp.float32 for x, w in zip(inputs, WIDTHS)):
            raise ValueError("expected the G1 FP32 tracking layout")
        packed = jnp.concatenate(inputs, axis=1)
        z, kin, status, saved = call(packed)
        qn, xp, xq, cv, sc = jnp.split(kin, np.cumsum(MOTION)[:-1], axis=1)
        ok = status[:, None] == 0
        y = (z[:, :Q], jnp.where(ok, z[:, Q:STATE], jnp.nan), z[:, STATE:STATE + V], qn,
             *(x.reshape(n, BODIES, -1) for x in (xp, xq, cv, sc)))
        residual = tuple(checkpoint_name(x, "rumoca_interval") for x in (packed, saved))
        return tuple(checkpoint_name(x, "rumoca_motion") for x in y), residual

    @jax.custom_vjp
    def step(q, v, warm, u, friction, com):
        return forward(q, v, warm, u, friction, com)[0]

    def reverse(residual, cot):
        packed, saved = residual
        state = jnp.concatenate(cot[:2], axis=1)
        motion = jnp.concatenate([c.reshape(n, -1) for c in cot[3:]], axis=1)
        grad, = pullback(packed, saved, state, motion)
        return (grad[:, :Q], grad[:, Q:STATE], jnp.zeros_like(cot[2]), grad[:, STATE:],
                jnp.zeros(n, jnp.float32), jnp.zeros((n, 3), jnp.float32))

    step.defvjp(forward, reverse)
    return step


def fingerprint(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


class Tracking:
    def __init__(self, library, module):
        self.module = Path(module)
        self.lib = load(library)
        self.sessions = {}
        self.info = {"engine": "rumoca", "cubin": fingerprint(module), "adapter": fingerprint(library)}

    def make(self, model, sizes, dr_pairs, dr_body, normal, clamp_kv, engine):
        expected = [i for i in range(model.npair)
                    if "_foot" in model.pair(i).name and model.pair(i).name.endswith("_floor")]
        if ((model.nq, model.nv, model.nu, model.nbody, model.opt.iterations, model.opt.timestep)
                != (Q, V, U, BODIES, 10, 0.005) or dr_body != model.body("torso_link").id
                or not expected or not np.array_equal(dr_pairs, expected)
                or (normal, clamp_kv, engine) != (3, 0, "tree")):
            raise ValueError("wrong model or derivative policy for the compiled interval")
        result = {}
        for n in sizes:
            if n not in self.sessions:
                self.sessions[n] = Session(self.lib, self.module, n)
            result[n] = SimpleNamespace(step=operator(self.sessions[n]), info=self.info)
        return result

    def finish(self):
        counts = {}
        failures = []
        for n, session in self.sessions.items():
            try:
                counts[n] = session.close()
            except RuntimeError as e:
                failures.append(str(e))
        if failures:
            raise RuntimeError(failures)
        return counts

    def train(self, out, args):
        from nablapo.cli import train
        engine.make = self.make
        engine.info = lambda phys: phys.info
        engine.remat_policy = lambda: jax.checkpoint_policies.save_only_these_names(
            "rumoca_motion", "rumoca_interval")
        engine.diagnostics = lambda: {"rumoca": "checked_at_close"}
        try:
            train.main(args)
            jax.effects_barrier()
        finally:
            counts = self.finish()
        if not counts or not any(a and b for a, b in counts.values()):
            raise RuntimeError("no Rumoca training pullbacks executed")
        with (out / "rumoca-submissions.tsv").open("x") as f:
            print("worlds", "forward", "reverse", "cubin", "adapter", sep="\t", file=f)
            for n, (a, b) in sorted(counts.items()):
                print(n, a, b, self.info["cubin"], self.info["adapter"], sep="\t", file=f)
        print("checked Rumoca forward and reverse submissions", counts)


def sample(n, seed):
    import mujoco
    from nablapo.tasks.tracking import motion, task
    from nablapo.tasks.tracking.env import BODIES as tracked
    model = mujoco.MjModel.from_xml_path(str(task.scene_path()))
    names = ["dance1_subject1", "sprint1_subject2", "jumps1_subject1", "fallAndGetUp1_subject1"]
    library = motion.load_lafan1(motion.lafan1_dir(), names, model, tracked)
    rng = np.random.default_rng(seed)
    clips = np.arange(n) % len(names)
    idx = rng.integers(library.starts[clips], np.r_[library.starts[1:], len(library.qpos)][clips] - 1)
    q, v = library.qpos[idx], library.qvel[idx]
    warm = rng.normal(0., 5., v.shape)
    control = library.qpos[idx + 1, 7:] + rng.normal(0., 0.04, (n, U))
    fr = rng.uniform(0.3, 1.2, n)
    com = rng.uniform(-0.025, 0.025, (n, 3))
    return tuple(jnp.asarray(x, jnp.float32) for x in (q, v, warm, control, fr, com))


def check_replay(actual, replay):
    for i, (a, b) in enumerate(zip(actual, replay, strict=True)):
        left, right = np.asarray(a), np.asarray(b)
        if not np.all(np.isfinite(left)) or not np.array_equal(left.view(np.uint32), right.view(np.uint32)):
            raise ValueError(f"checkpoint/replay nonfinite value or bit mismatch on port {i}")


def crowded_probe(model, session, inputs, seeds):
    # This pose is solely a storage regression case, outside the score.
    # Sink the neutral pose far enough that the fourth tick still exceeds
    # the legacy 192-row bound even as the solver pushes the robot upward.
    pose = np.asarray(model.qpos0, np.float32).copy()
    pose[2] = -0.85
    q, v, warm, u, fr, com = inputs
    stress = (q.at[0].set(pose), v.at[0].set(0), warm.at[0].set(0),
              u.at[0].set(pose[7:]), fr, com.at[0].set(0))
    z, _, status, _ = recorder(session)(jnp.concatenate([a.reshape(session.n, -1) for a in stress], axis=1))
    contacts, rows = map(int, np.asarray(z[0, 3 * V + 2:3 * V + 4]))
    if int(status[0]) or not (48 < contacts <= 64 and 192 < rows <= 4 * contacts + U):
        raise ValueError(f"invalid crowded step with {contacts} contacts and {rows} rows")
    y, saved = jax.vjp(operator(session), *stress)
    z, replay = jax.vjp(operator(session, replay=True), *stress)
    check_replay((*y, *saved(seeds)), (*z, *replay(seeds)))
    print(f"crowded checkpoint matched full replay with {contacts} contacts and {rows} rows")


def paired_pullbacks(reference, candidate, seeds, expected, actual, repetitions):
    # Pass both residuals and seeds as dynamic operands. Keep all inputs
    # resident and include JAX dispatch, packing and completion in both arms.
    apply = jax.jit(lambda pull, cot: pull(cot))
    calls = (reference, candidate)
    last = [None, None]
    samples = []
    jax.block_until_ready(seeds)
    for pair in range(-4, repetitions):
        elapsed = [0, 0]
        first = pair % 2
        for i in (first, 1 - first):
            start = perf_counter_ns()
            last[i] = jax.block_until_ready(apply(calls[i], seeds))
            elapsed[i] = perf_counter_ns() - start
        if pair >= 0:
            samples.append((pair, ("nabla", "rumoca")[first], *elapsed))
    for baseline, repeated in zip((expected, actual), last, strict=True):
        check_replay(baseline, repeated)
    return samples


def probe(tracking, out, n, seed, repetitions):
    from nablapo.tasks.g1 import model as g1
    from nablapo.tasks.tracking.task import scene_path
    model, _ = g1.build_model(scene_path())
    pairs = [i for i in range(model.npair) if "_foot" in model.pair(i).name and model.pair(i).name.endswith("_floor")]
    args = (model, (n,), np.asarray(pairs), model.body("torso_link").id, 3, 0, "tree")
    inputs = sample(n, seed)
    reference = engine.make(*args)[n]
    rng = np.random.default_rng(seed + 1)
    y, reference_pull = jax.vjp(reference.step, *inputs)
    seeds = tuple(jnp.asarray(rng.normal(size=v.shape), jnp.float32) for v in y)
    expected = (*y, *reference_pull(seeds))
    try:
        step = tracking.make(*args)[n].step
        y, backward = jax.vjp(step, *inputs)
        # Overwrite every private interval slot before consuming the saved
        # state. A test with only one forward could pass using stale scratch.
        jax.block_until_ready(step(*(jnp.roll(x, 1, axis=0) for x in inputs)))
        actual = (*y, *backward(seeds))
        replay = operator(tracking.sessions[n], replay=True)
        check, recompute = jax.vjp(replay, *inputs)
        check_replay(actual, (*check, *recompute(seeds)))
        print("checkpoint matched full replay bit for bit")
        crowded_probe(model, tracking.sessions[n], inputs, seeds)
        samples = paired_pullbacks(reference_pull, backward, seeds,
                                   expected[len(y):], actual[len(y):], repetitions)
    finally:
        print("checked submissions", tracking.finish())
    names = ("q", "v", "warm", "normalized", "xpos", "xquat", "cvel", "subtree", "dq", "dv", "dw", "du", "dfr", "dcom")
    out.mkdir()
    with (out / "pullbacks.tsv").open("x") as f:
        print("pair", "first", "nabla_ns", "rumoca_ns", sep="\t", file=f)
        for row in samples:
            print(*row, sep="\t", file=f)
    with (out / "probe.tsv").open("x") as f:
        print("name", "max_abs", "rel_l2", "exact", "size", "index", "expected", "actual", sep="\t", file=f)
        for name, x, ref in zip(names, actual, expected, strict=True):
            a, b = np.asarray(x, np.float64), np.asarray(ref, np.float64)
            if a.shape != b.shape or not np.all(np.isfinite([a, b])):
                raise ValueError(f"{name} shapes or nonfinite values")
            diff = a-b
            i = np.abs(diff).argmax()
            relative = np.linalg.norm(diff) / max(1., np.linalg.norm(b))
            line = [name, np.abs(diff).max(), relative, (a == b).sum(), a.size, i, b.flat[i], a.flat[i]]
            print(*line, sep="\t", file=f)
            print(*line, sep="\t")


if __name__ == "__main__":
    runner = Tracking(*sys.argv[1:3])
    if sys.argv[3] == "--probe":
        probe(runner, Path(sys.argv[4]), *map(int, sys.argv[5:]))
    else:
        runner.train(Path(sys.argv[sys.argv.index("--out")+1]), sys.argv[3:])
