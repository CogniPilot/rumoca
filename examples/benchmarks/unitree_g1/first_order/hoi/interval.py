# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""External comparison only. Record the original G1 + free box step and VJP."""

from hashlib import sha256

import jax.numpy as jnp
import numpy as np
from nablaengine import jax_ffi
from nablaengine.forest_engine import tape


def same_bits(got, expected, name):
    if not np.array_equal(np.asarray(got).view("<u4"), np.asarray(expected).view("<u4")):
        raise ValueError(f"{name} changed during replay")


def record_dynamics(env, frames, out, provenance):
    if len(frames) != 656 or env.cfg.solver_iterations != 5 or env._sur:
        raise ValueError("expected the full five-iteration carry clip without surrogates")
    arrays = [np.concatenate(x) for x in zip(*frames, strict=True)]
    n = 4 * len(frames)
    if [x.shape for x in arrays] != [(n, d) for d in (43, 41, 41, 29, 43, 41, 41)]:
        raise ValueError("unexpected physics interface")
    q, v, warm, ctrl = map(jnp.asarray, arrays[:4])
    out.mkdir()
    info = jax_ffi.init()
    if (info["engine"], info["version"], info["maxcon"]) != ("forest", "1.0.5", 64):
        raise ValueError("unexpected reference build")
    metadata = {
        "worlds": n,
        "iterations": 5,
        "engine": info["engine"],
        "version": info["version"],
        "key": info["key"],
        "actor": provenance["checkpoint_sha256"],
        "protocol": provenance["protocol_sha256"],
    }

    def write(name, *parts, count=n):
        vals = np.concatenate([np.asarray(x, dtype="<f4").reshape(count, -1) for x in parts], axis=1)
        if not np.isfinite(vals).all():
            raise ValueError(f"nonfinite {name}")
        vals.tofile(out / f"{name}.bin")
        metadata[name] = sha256(vals.tobytes()).hexdigest()

    m = env.m
    if (m.npair, m.ngeom) != (536, 35):
        raise ValueError("unexpected pair or geometry count")
    write("pairs", m.pair_geom1, m.pair_geom2, m.pair_dim, m.pair_friction[:, 0], count=m.npair)
    rng = np.random.default_rng(5489)
    seed = jnp.asarray(rng.standard_normal((n, 84), dtype=np.float32))
    friction, com = jnp.ones(n), jnp.zeros((n, env.cw))
    write("input", q, v, warm, ctrl, seed)
    for ticks in (1, 4):
        x, y, z, _, con, records = jax_ffi.forward(
            q, v, warm, ctrl, friction, com, iterations=5, substeps=ticks, tape=True, contacts=True
        )
        if ticks == 4:
            for value, expected in zip((x, y, z), arrays[4:], strict=True):
                same_bits(value, expected, "evaluation state")
        data = tape.decode(np.asarray(records).reshape(n, ticks, -1), env.m, 64, 320)
        if np.any(data["unsupported"]):
            raise ValueError("unsupported contact or constraint row")
        ct = jax_ffi.contact_table(con)
        pair = np.asarray(ct["pair"])
        same_bits(pair, data["pair"][:, -1].astype(np.int32), "contact ordering")
        if ticks == 1:
            fields = [pair[..., None], data["slot"][..., -1, :, None], np.asarray(ct["dist"])[..., None],
                      np.asarray(ct["pos"]), np.asarray(ct["normal"])]
            rows = np.concatenate(fields, axis=-1)
            write("contacts", np.where(pair[..., None] >= 0, rows, 0))
        dx, dy, du, _ = jax_ffi.backward(
            records, friction, com, seed[:, :43], seed[:, 43:], substeps=ticks,
            clamp_kv=env.cfg.engine_clamp_kv, normal=env.cfg.engine_normal,
        )
        stats = np.stack([data[key] for key in ("niter", "ncon", "nefc", "nlim")], axis=-1)
        write(f"step{ticks}", x, y, z, stats, dx, dy, du)
        print(f"{ticks} tick(s), {n} samples, peak rows {data['nefc'].max()}, peak contacts {data['ncon'].max()}")
    with (out / "capture.toml").open("w", encoding="utf-8") as f:
        for k, v in metadata.items():
            print(f"{k} = {v}" if isinstance(v, int) else f'{k} = "{v}"', file=f)
