# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Time the upstream NablaEngine MicroDuck BAM forward on its own test states."""

import argparse
import json
from pathlib import Path
import sys

import jax
import numpy as np

# xtask sets the working directory to the checked NablaEngine revision.
sys.path.insert(0, str(Path.cwd() / "scripts"))
import bam_check
from paper_bench import common
from nablaengine import jax_ffi, provenance


def measure(arrays, friction, iterations, substeps):
    n = len(arrays["qpos"])
    inputs = [arrays[k] for k in ("qpos", "qvel", "warm", "ctrl")]
    inputs.extend([np.full(n, friction), np.zeros((n, 3)), arrays["act"]])
    args = tuple(jax.device_put(np.ascontiguousarray(x, np.float32)) for x in inputs)

    def step(q, v, w, u, f, com, act):
        return jax_ffi.forward(q, v, w, u, f, com, act=act, iterations=iterations, substeps=substeps)

    # The paper's timing protocol dispatches the same compiled forward on
    # resident inputs, synchronizing the whole output tuple after each round.
    compiled = jax.jit(step).lower(*args).compile()
    result = None

    def call():
        nonlocal result
        result = compiled(*args)

    timing = common.timeit(call, lambda: jax.block_until_ready(result), latency=10)
    q, v, w, act, info = jax.device_get(result)
    if any(not np.isfinite(x).all() for x in (q, v, w, act)) or np.any(info[:, 3]):
        raise RuntimeError("invalid or unsupported MicroDuck world")
    if not np.array_equal(act[:, -2:], np.float32(arrays["act"][:, -2:])):
        raise RuntimeError("BAM supply state changed")
    contacts = np.flatnonzero(info[:, 1] > 0)
    if not len(contacts):
        raise RuntimeError("no floor contacts in the measured states")
    return dict(worlds=n, with_contact=len(contacts), first_contact=int(contacts[0]), timing=timing)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--worlds", type=int, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    if jax.default_backend() != "gpu":
        raise RuntimeError("NablaEngine MicroDuck timing requires the GPU")

    model, pairs, body, pose, substeps = bam_check.load("microduck")
    actuator = bam_check.Bam()
    ref = bam_check.bam.Reference(model, actuator)
    data = bam_check.corpus(ref, pose, substeps, args.worlds, np.random.default_rng(0))
    # Require the same states and controls used for the upstream correctness gate.
    with np.load(args.output / "gate.npz") as gate:
        for name, values in data.items():
            if not np.array_equal(values[:64], gate["in_" + name]):
                raise RuntimeError(f"upstream corpus diverged at {name}")

    meta = jax_ffi.init(model=model, foot_pairs=pairs, com_body=body, actuator=actuator)
    options = (model.pair_friction[pairs[0], 0], int(model.opt.iterations), substeps)
    batch = measure(data, *options)
    i = batch["first_contact"]
    single = measure({k: v[i:i+1] for k, v in data.items()}, *options)
    summary = dict(provenance=provenance.provenance(), gpu=jax.devices()[0].device_kind,
                   engine=meta["engine"], bam=meta["actuator"], iterations=options[1],
                   substeps=substeps, single=single, batch=batch)
    (args.output / "timing.json").write_text(json.dumps(summary, allow_nan=False))


if __name__ == "__main__":
    main()
