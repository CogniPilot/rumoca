# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""External JAX control only. Replace the regression scan by one CUDA submission."""

import ctypes as ct
from functools import wraps
import inspect
from math import prod
from pathlib import Path
from types import FunctionType, SimpleNamespace
import sys

import jax
import jax.numpy as jnp
from jax.experimental.buffer_callback import buffer_callback
import numpy as np
import optax
from nablapo.core import targets
from nablapo_regression import adam, draw_ids


class Region(ct.Structure):
    _fields_ = [("address", ct.c_uint64), ("bytes", ct.c_size_t)]


def region(buffer):
    data = buffer.__cuda_array_interface__
    if data.get("strides") is not None:
        raise ValueError("expected dense device memory")
    return Region(data["data"][0], prod(data["shape"]) * np.dtype(data["typestr"]).itemsize)


class Session:
    def __init__(self, folder, blas):
        self.lib = lib = ct.CDLL(str(Path(folder) / "libactor_update.so"))
        lib.rumoca_actor_open.argtypes = [ct.c_char_p, ct.c_char_p, ct.POINTER(ct.c_uint32), ct.c_size_t]
        lib.rumoca_actor_open.restype = ct.c_void_p
        lib.rumoca_actor_submit.argtypes = [ct.c_void_p, ct.c_void_p, ct.POINTER(Region), ct.c_size_t]
        lib.rumoca_actor_submit.restype = ct.c_int32
        lib.rumoca_actor_close.argtypes = [ct.c_void_p]
        lib.rumoca_actor_close.restype = ct.c_int64
        self.paths = (str(Path(folder) / "fit.cubin").encode(), str(blas).encode())
        self.dims = self.handle = None

    def bind(self, actor, cfg, rows):
        def widths(layers):
            return [layers[0][0].shape[0], *(b.size for _, b in layers)]

        enc, dec = widths(actor["enc"]), widths(actor["dec"])
        dims = [rows, cfg.batch, cfg.steps, len(enc), *enc, *dec]
        if self.handle:
            if dims != self.dims:
                raise ValueError("actor dimensions changed while tracing")
            return
        words = (ct.c_uint32 * len(dims))(*dims)
        self.dims = dims
        self.handle = self.lib.rumoca_actor_open(*self.paths, words, len(dims))
        if not self.handle:
            raise RuntimeError("could not initialize the native actor session")

    def submit(self, ctx, outputs, *args):
        ports = [region(b) for b in (*args, *outputs)]
        regions = (Region * len(ports))(*ports)
        if self.lib.rumoca_actor_submit(self.handle, ctx.stream, regions, len(ports)):
            raise RuntimeError("native actor submission failed")

    def close(self):
        if not self.handle:
            raise RuntimeError("native actor graph was never bound")
        handle, self.handle = self.handle, None
        count = self.lib.rumoca_actor_close(handle)
        if count <= 0:
            raise RuntimeError("native actor session failed its completion checks")
        return count


def packed(params):
    pieces = [leaf.reshape(-1) for k in ("enc", "dec") for leaf in jax.tree.leaves(params[k])]
    if not all(value.dtype == jnp.float32 for value in pieces):
        raise TypeError("expected FP32 actor state")
    return jnp.concatenate(pieces)


def unpack(template, flat):
    pos = 0

    def take(x):
        nonlocal pos
        pos += x.size
        return flat[pos - x.size:pos].reshape(x.shape)

    result = {k: jax.tree.map(take, template[k]) for k in ("enc", "dec")}
    if pos != flat.size:
        raise ValueError("unexpected optimizer width")
    return result


def advance(state, params, m, v, steps):
    def counter(x):
        if isinstance(x, optax.ScaleByAdamState):
            return x._replace(count=x.count + steps, mu=unpack(params, m), nu=unpack(params, v))
        if isinstance(x, optax.ScaleByScheduleState):
            return x._replace(count=x.count + steps)
        raise ValueError(f"unexpected optimizer state {type(x)}")

    def has_count(x):
        return isinstance(x, (optax.ScaleByAdamState, optax.ScaleByScheduleState))

    return jax.tree.map(counter, state, is_leaf=has_count)


def regression(session, cfg, horizon, n, mirror, scale, lr_fn):
    def scan(body, initial, keys):
        if body.__name__ != "reg" or body.__module__ != targets.__name__ or len(keys) != cfg.steps:
            raise ValueError("expected one upstream policy scan")
        params, state = initial
        buf = inspect.getclosurevars(body).nonlocals["buf"]
        session.bind(params, cfg, horizon * n)
        moment = adam(state)
        values = packed(params)
        shape = jax.ShapeDtypeStruct(values.shape, jnp.float32)
        results = (shape, shape, shape, jax.ShapeDtypeStruct((cfg.steps,), jnp.float32))
        ids = draw_ids(cfg, horizon, n, keys)
        rates = jax.vmap(lr_fn)(moment.count + jnp.arange(cfg.steps))

        def mapping(transform, width):
            return transform(jnp.arange(1, width + 1, dtype=jnp.float32)).astype(jnp.int32)

        hist, goal = buf["hist"][0], buf["goal"][0]
        if hist.dtype != jnp.bfloat16 or goal.dtype != jnp.bfloat16:
            raise TypeError("expected BF16 input features")
        fit, m, v, loss = buffer_callback(session.submit, results)(
            hist.view(jnp.uint16), mapping(mirror.hist, hist.shape[-1]),
            goal.view(jnp.uint16), mapping(mirror.goal, goal.shape[-1]),
            ids, rates, moment.count, buf["w"][0], buf["symw"][0], buf["tgt"][0],
            scale, mapping(mirror.action, scale.size), values, packed(moment.mu), packed(moment.nu))
        return (unpack(params, fit), advance(state, params, m, v, cfg.steps)), loss

    return scan


def attach(session):
    factory = targets.make_update

    @wraps(factory)
    def intercept(*args, **kwargs):
        bound = inspect.signature(factory).bind(*args, **kwargs)
        bound.apply_defaults()
        x = bound.arguments
        cfg = x["cfg"]
        if (cfg.windows != 1 or cfg.mirror_loss != 0.1 or cfg.steps_early
                or cfg.eps != 1e-8 or cfg.update_rms_clip or x["n_groups"] != 1):
            raise ValueError("expected the pinned single-window mirrored fit")
        scan = regression(session, cfg, x["horizon"], x["n"], x["mirror"],
                          x["action_scale"], x["lr_fn"])
        # Only the pinned update's direct scan sees this substitution.
        # Keep all target construction, random splitting and other scans.
        update = factory(*args, **kwargs)
        lax = SimpleNamespace(**{**vars(jax.lax), "scan": scan})
        api = SimpleNamespace(**{**vars(jax), "lax": lax})
        return FunctionType(update.__code__, {**update.__globals__, "jax": api},
                            update.__name__, update.__defaults__, update.__closure__)

    targets.make_update = intercept


def check_state(name, actual, expected, before=None, limit=0.01):
    ref = packed(expected)
    got = packed(actual)
    denom = ref if before is None else ref - packed(before)
    relative = float(jnp.linalg.norm(got - ref) / jnp.maximum(jnp.linalg.norm(denom), 1e-30))
    if not relative <= limit:
        raise RuntimeError(f"{name} difference {relative} exceeds {limit}")
    return f"{name}={relative:.6g}"


def validate(root, folder, library):
    from compare_regression import inputs

    reference, args = inputs(root)
    session = Session(folder, library)
    attach(session)
    candidate, _ = inputs(root)
    reference = jax.jit(reference)
    candidate = jax.jit(candidate)
    p, buf, grad, outs, key = args
    try:
        for i in range(3):
            actual, state, loss, _ = jax.block_until_ready(candidate(p, buf, grad, outs, key))
            expected, next_buf, avg, _ = jax.block_until_ready(reference(p, buf, grad, outs, key))
            ma, me = adam(state["opt"]), adam(next_buf["opt"])
            np.testing.assert_array_equal(ma.count, me.count)
            np.testing.assert_allclose(loss, avg, rtol=0.001, atol=0)
            print(f"Adam step {int(ma.count)}, loss {float(loss):.8g}, reference {float(avg):.8g}",
                  check_state("update", actual, expected, p), check_state("m", ma.mu, me.mu),
                  check_state("v", ma.nu, me.nu), flush=True)
            key = jax.random.split(key)[0]
            p, buf = expected, next_buf
    finally:
        count = session.close()
    if count != 3:
        raise RuntimeError("expected three native actor updates")

    return count


if __name__ == "__main__":
    trace, out, folder, library = map(Path, sys.argv[1:])
    checked = validate(trace, folder, library)
    out.mkdir()
    (out / "actor.checks").write_text(str(checked))
