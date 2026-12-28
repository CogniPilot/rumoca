# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Stream a single upstream evaluation into the compiled Modelica checker."""

import struct
import subprocess
import sys
from pathlib import Path
from unittest.mock import patch

import jax
import jax.numpy as jnp
import numpy as np

from nablapo.eval.runner import RunEvaluator
from nablapo.tasks.hoi import evaluate


TERMS = (
    "root_pos", "root_ori", "body_pos", "body_ori", "body_lin_vel", "body_ang_vel",
    "action_rate", "joint_limit", "contact", "object_pos", "object_ori",
)


def capture(bind, sink):
    def batched(env, tables):
        ops = bind(env, tables)
        original, e = ops["reward"], ops["env"]
        if e.k_anc != 7 or e.qa != 36 or e.n_pairs != 11:
            raise ValueError("unexpected G1 body or object layout")

        def reward(prev, state, action):
            total, terms = original(prev, state, action)
            f, a = state.index, state.aux
            joint = state.qpos[:, 7:e.qa]
            touch = e.contact_features(state)["contact"]
            position, angle, _ = e.object_errors(state)
            fields = (
                a["pos"], e.rb_pos[f], a["R"], e.rb_R[f],
                a["lin"], e.rb_lin[f], a["ang"], e.rb_ang[f],
                joint, jnp.broadcast_to(e.soft_lo, joint.shape),
                jnp.broadcast_to(e.soft_hi, joint.shape), prev.prev_a, state.prev_a,
                touch, e.labels[f], jnp.broadcast_to(e.w_pair, touch.shape),
                a["po"], e.ref_qpos[f, e.qa:e.qa + 3], a["Ro"], e.ref_objR[f],
                *(terms[name] for name in TERMS), position, angle,
            )
            rows = jnp.concatenate([x.reshape((256, -1)) for x in fields], axis=1)
            if rows.shape != (256, 719):
                raise ValueError(f"unexpected replay shape {rows.shape}")
            jax.debug.callback(sink, rows, ordered=True)
            return total, terms

        ops["reward"] = reward
        return ops

    return batched


def main(run, update, binary):
    actor = Path(run) / "ckpt" / f"actor_{int(update):06d}.npz"
    runner = RunEvaluator(run, "hoi_box_nominal")
    ev = runner.ev
    if (ev.n, ev.steps, len(ev.names)) != (256, 656, 1):
        raise ValueError("unexpected evaluator dimensions")
    rollout = ev.fn
    alive = []

    def record(*args):
        out, ret = rollout(*args)
        alive.append(out["up"][-1])
        return out, ret

    with subprocess.Popen([binary], stdin=subprocess.PIPE) as process:
        def stream(rows):
            process.stdin.write(np.asarray(rows, dtype="<f4").tobytes())

        with patch.object(evaluate, "batched", capture(evaluate.batched, stream)), \
                patch.object(ev, "fn", record):
            scores = runner.evaluate(actor)
            jax.effects_barrier()
        if len(alive) != 1 or scores["update"] != int(update) or scores["actor"] != "ema":
            raise ValueError("unexpected actor or clip count")
        process.stdin.write(np.asarray(alive[0], dtype=np.uint8).tobytes())
        process.stdin.write(struct.pack("<I", round(256 * scores["success"])))
        process.stdin.close()
        if process.wait():
            raise RuntimeError("Modelica scoring comparison failed")


if __name__ == "__main__":
    main(*sys.argv[1:])
