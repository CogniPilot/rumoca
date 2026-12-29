# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""External scoring only. Use the unmodified NablaPO evaluator and its reset draws."""
import sys
from pathlib import Path

import jax
import jax.numpy as jnp
import numpy as np
from nablapo.eval.runner import RunEvaluator
from nablapo.nets import actor as policy


def read_actor(path, spec):
    flat = np.fromfile(path, dtype="<f4")
    pos = 0
    template = policy.init(jax.random.PRNGKey(0), spec)
    if set(template) != {"enc", "dec"} or not np.isfinite(flat).all():
        raise ValueError("expected a finite encoder/decoder actor")
    actor = {}
    for name in ("enc", "dec"):
        actor[name] = []
        for layer in template[name]:
            params = []
            for x in layer:
                params.append(jnp.asarray(flat[pos:pos + x.size].reshape(x.shape)))
                pos += x.size
            actor[name].append(tuple(params))
    if pos != len(flat):
        raise ValueError("unexpected trailing parameters")
    return actor


def main(reference, *weights):
    runner = RunEvaluator(reference, "hoi_box_nominal")
    ev = runner.ev
    if (ev.n, ev.steps, len(ev.names)) != (256, 656, 1):
        raise ValueError("unexpected carry protocol")
    print("weights\tsuccess\tupright\treturn\tmean_error_m\tmean_peak_deg")
    for path in weights:
        r = ev.evaluate(read_actor(Path(path), runner.spec))
        print(path, round(ev.n * r["success"]), round(ev.n * r["no_fall"]),
              r["return"], r["object_err"], r["ori_max_deg"], sep="\t", flush=True)


if __name__ == "__main__":
    main(*sys.argv[1:])
