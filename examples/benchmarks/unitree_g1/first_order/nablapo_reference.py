# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""External NablaPO comparison with the Rumoca replay schedule.

Keep the pinned collector, sampling RNG, restoration, adjoints, and learner.
The adapter supplies JAX gathers from tables compiled from ReplayHistory.mo.
Use the check mode to compare every draw to the unmodified storage in situ.
"""

from functools import wraps
from pathlib import Path
import sys

import jax
import jax.numpy as jnp
import numpy as np

from nablapo.cli.train import main
from nablapo.core import collector
from nablapo.tasks.joystick.env import HIST, NH
import tracking_reference


class Gather:
    def __init__(self, file, frames, newest_first):
        rows, width, cap, order = np.fromfile(file, dtype="<i4", count=4)
        if width != frames or order != newest_first or cap != rows + frames - 1:
            raise ValueError("incompatible history extent or order")
        self.rows = int(rows)
        self.cap = int(cap)
        self.next = np.fromfile(file, dtype="<i4", count=cap)
        self.source = np.fromfile(file, dtype="<i4", count=cap * width).reshape(cap, width)
        self.lag = np.fromfile(file, dtype="<i4", count=width * width).reshape(width, width)
        self.newest = 0 if newest_first else -1

    def init(self, window, rows):
        if self.rows != rows:
            raise ValueError("incompatible history depth")
        value = window[:, self.newest]
        # Upstream staggers initial episode counters. Seed the prehistory
        # before slot zero even when these counters exceed the frame count.
        seed = self.source[0, self.lag[-1]]
        data = jnp.zeros((self.cap,) + value.shape, value.dtype)
        data = data.at[seed].set(window.swapaxes(0, 1))
        return data, jnp.zeros(rows, jnp.int32), jnp.int32(0)

    def put(self, ring, row, window):
        data, slots, cursor = ring
        cursor = jnp.asarray(self.next)[cursor]
        return data.at[cursor].set(window[:, self.newest]), slots.at[row].set(cursor), cursor

    def take(self, ring, pick, age):
        data, slots, _ = ring
        row, lane = jnp.divmod(pick, data.shape[1])
        lag = jnp.take(jnp.asarray(self.lag), age, axis=0, mode="clip")
        source = jnp.asarray(self.source)[slots[row, None], lag]
        return data[source, lane[:, None]]


class Projected:
    """The collector's stateless compact operation without the two sliding arrays."""

    def __init__(self, env):
        self.env = env

    def __getattr__(self, name):
        return getattr(self.env, name)

    def compact(self, state):
        item = self.env.compact(state)
        return dict(item, hist=None, xi=item["xi"]._replace(phist=None))


def attach(plan, check):
    checks = []

    def check_bits(matches):
        if not bool(matches):
            raise RuntimeError("sampled replay history differs from upstream")
        checks.append(True)

    with Path(plan).open("rb") as file:
        proprio = Gather(file, HIST, False)
        pelvis = Gather(file, NH, True)
        if file.read(1):
            raise ValueError("unexpected replay table")
    original_init = collector.init_replay
    original_collect = collector.make_collect
    original_draw = collector.draw_starts

    def init(env, state, rows):
        pool, ptr = original_init(env if check else Projected(env), state, rows)
        return (pool, proprio.init(state.hist, rows), pelvis.init(state.xi.phist, rows)), ptr

    def make(env, *args, **kwargs):
        collect = original_collect(env if check else Projected(env), *args, **kwargs)

        @wraps(collect)
        def step(actor, state, storage, ptr, *args, **kwargs):
            pool, h, p = storage
            s, updated, *rest = collect(actor, state, pool, ptr, *args, **kwargs)
            row = ptr[0] // state.index.shape[0]
            return (s, (updated, proprio.put(h, row, s.hist), pelvis.put(p, row, s.xi.phist)), *rest)

        return step

    def draw(env, storage, ptr, n, key, tables, *, merge=None, **kwargs):
        pool, h, p = storage
        tagged = dict(pool, row_id=jnp.arange(pool["index"].shape[0], dtype=jnp.int32))

        def restore(rows, key, tables):
            pick = rows.pop("row_id")
            hist = proprio.take(h, pick, rows["ep"])
            phist = pelvis.take(p, pick, rows["ep"])
            if check:
                same = jnp.all(hist.view(jnp.uint32) == rows["hist"].view(jnp.uint32))
                same &= jnp.all(phist.view(jnp.uint32) == rows["xi"].phist.view(jnp.uint32))
                jax.debug.callback(check_bits, same, ordered=True)
            rows = dict(rows, hist=hist, xi=rows["xi"]._replace(phist=phist))
            return rows if merge is None else merge(rows, key, tables)

        return original_draw(env, tagged, ptr, n, key, tables, merge=restore, **kwargs)

    collector.init_replay = init
    collector.make_collect = make
    collector.draw_starts = draw
    return checks


if __name__ == "__main__":
    witness = sys.argv[2] == "check"
    if sys.argv[2] != "original":
        checks = attach(sys.argv[1], witness)
    guidance = sys.argv[3]
    if guidance != "-":
        traced = tracking_reference.attach(guidance)
    folder, library = sys.argv[4:6]
    session = None
    if folder != "-":
        import nablapo_native
        session = nablapo_native.Session(folder, library)
        nablapo_native.attach(session)
    try:
        result = main(sys.argv[6:])
        jax.effects_barrier()
    finally:
        if session is not None:
            count = session.close()
            out = Path(sys.argv[sys.argv.index("--out") + 1])
            (out / "actor.checks").write_text(str(count))
    if guidance != "-" and not traced:
        raise RuntimeError("the training graph omitted the requested score")
    if witness:
        jax.effects_barrier()
        Path(sys.argv[1]).with_suffix(".checks").write_text(str(len(checks)))
    sys.exit(result)
