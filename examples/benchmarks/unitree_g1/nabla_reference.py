# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation
"""External comparator for NablaEngine's G1 forward benchmark.

Run from the pinned NablaEngine checkout. The timed operation and sampling
protocol follow scripts/paper_bench/ours.py (2026 The NablaEngine Authors).
Compilation, numerical checks and file output are outside the timing window.
"""

import argparse
from functools import partial
from pathlib import Path
import sys

import jax
import numpy as np

sys.path[:0] = [str(Path.cwd() / d) for d in ("scripts/paper_bench", "src")]
import common
from g1_reference import CASE_LISTS, digest, fields, provenance, sample, write_case, write_ticks
from nablaengine import fixtures, jax_ffi
from nablaengine.g1_engine import tape


def free_state(worlds):
    """Keep the DrivenFlight test in lane zero and vary the other lanes."""
    model, meta = fixtures.load_model()
    home = model.key("home")
    controls = home.ctrl.copy()
    controls[0] += 0.06
    controls[14] -= 0.05
    # The scalar replaces both sliding coefficients of all foot-floor pairs.
    # The three COM words are a local offset from the fixture's torso inertia.
    friction = model.pair_friction[meta["foot_pairs"], :2]
    if not np.all(friction == 1.0) or meta["torso_body"] != "torso_link":
        raise ValueError("Unexpected G1 friction or COM configuration")
    state = {
        "qpos": fixtures.free_flight_states(model, np.tile(home.qpos, (worlds, 1)), lift=1.0),
        "qvel": np.zeros((worlds, model.nv), np.float32),
        "qacc_warmstart": np.zeros((worlds, model.nv), np.float32),
        "ctrl": np.tile(controls.astype(np.float32), (worlds, 1)),
        "friction": np.ones(worlds, np.float32),
        "com": np.zeros((worlds, 3), np.float32),
    }
    # Vary the inputs independently so swapped strides and stale lanes show up.
    rng = np.random.default_rng(0)
    for block, amplitude in ((state["qvel"], 0.1), (state["ctrl"], 0.03), (state["com"], 0.01)):
        block[1:] += rng.uniform(-amplitude, amplitude, block[1:].shape).astype(np.float32)
    for key, width in (("cot_qpos", 36), ("cot_qvel", 35)):
        state[key] = rng.standard_normal((worlds, width)).astype(np.float32)
    return state


def measure(inputs):
    """Time four 5 ms steps with the original state supplied on every call."""
    step = partial(jax_ffi.step, iterations=10, substeps=4)
    compiled = jax.jit(step).lower(*inputs).compile()
    latest = None

    def submit():
        nonlocal latest
        latest = compiled(*inputs)

    rounds, timing = sample(submit, lambda: jax.block_until_ready(latest))
    # The same forward function without the custom VJP also exposes info.
    q, v, warm, info = jax_ffi.forward(*inputs, iterations=10, substeps=4)
    for actual, checked in zip(latest, (q, v, warm), strict=True):
        if not np.array_equal(actual, checked):
            raise ValueError("Timed step and diagnostic forward disagree")
    if jax_ffi.read_diagnostics()["fwd_unsupported_worlds"] != 0:
        raise ValueError("Unsupported contact or capacity overflow in G1 forward")
    return rounds, timing, (*latest, info)


def record_tape(folder, inputs, results, cotangents):
    """Read the analytic adjoint's trajectory outside the forward timer."""
    model, _ = fixtures.load_model()
    worlds = len(inputs[0])
    q, v, warm, info, records = jax_ffi.forward(*inputs, iterations=10, substeps=4, tape=True)
    if any(not np.array_equal(x, y) for x, y in zip((q, v, warm, info), results, strict=True)):
        raise ValueError("Taped and untaped forward states disagree")
    trace = tape.decode(np.asarray(records).reshape(worlds, 4, -1), model)
    if np.any(trace["unsupported"]) or not np.array_equal(trace["qacc"][:, -1], warm):
        raise ValueError("Unsupported tape record or warm-start mismatch")
    post = []
    for key, before, after in (("qpos", inputs[0], q), ("qvel", inputs[1], v)):
        if not np.array_equal(trace[key][:, 0], before):
            raise ValueError(f"Tape begins with different {key}")
        post.append(np.concatenate((trace[key][:, 1:], np.asarray(after)[:, None]), axis=1))
    stats = np.stack([trace[k] for k in ("niter", "ncon", "nefc", "nlim")], axis=-1)
    write_ticks(folder, (*post, trace["qacc"]), stats)
    trace["qacc_adv"].astype("<f4").tofile(folder / "advanced.bin")
    if tape.factor_forms(model)["L_Q"] != "dense":
        raise ValueError("The G1 implicit reference must use the dense lower factor")
    factor = trace["L_Q"].astype("<f4")
    if factor.shape != (worlds, 4, 630) or not np.isfinite(factor).all():
        raise ValueError("Bad implicit factor in the G1 adjoint tape")
    factor.tofile(folder / "implicit.bin")
    trace["flags"].astype("<u4").tofile(folder / "flags.bin")
    pairs = np.stack((trace["pair"], trace["slot"]), axis=-1)
    pairs.astype("<i4").tofile(folder / "pairs.bin")
    # "exact" mode in the pinned paper benchmark. No cotangent for the warm start.
    dq, dv, du, flags = jax_ffi.backward(records, *inputs[4:], *cotangents,
                                        substeps=4, clamp_kv=1, normal=0)
    values = fields((*cotangents, dq, dv, du),
                    {"cot_q": 36, "cot_v": 35, "grad_q": 36, "grad_v": 35, "grad_u": 29}, worlds)
    for key, value in values.items():
        value.tofile(folder / f"{key}.bin")
    np.asarray(flags, dtype="<u4").tofile(folder / "adjoint_flags.bin")
    diag = jax_ffi.read_diagnostics()
    if (diag["bwd_rows"] != worlds or diag["nonfinite_rows"] or diag["replay_mismatch_worlds"]
            or diag["fwd_unsupported_worlds"]):
        raise ValueError(f"Invalid G1 gradient capture {diag}")
    print(f"{folder.name} {worlds} exact VJPs, {trace['nonconv'].sum()} unconverged steps, "
          f"{trace['singular'].sum()} singular steps", flush=True)


def capture(name, worlds, output, device):
    state = free_state(worlds) if name == "free" else common.load_states(name, nworld=worlds)
    host = tuple(state[key] for key in common.STATE_KEYS)
    inputs = tuple(jax.device_put(x, device) for x in host)
    rounds, timing, results = measure(inputs)
    write_case(output / name, worlds, host, results, rounds, timing)
    cotangents = tuple(jax.device_put(state[key], device) for key in ("cot_qpos", "cot_qvel"))
    record_tape(output / name, inputs, results, cotangents)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--worlds", type=int, choices=(1, 4096), required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--cases", choices=CASE_LISTS, required=True)
    parser.add_argument("--read-stages", action="store_true")
    args = parser.parse_args()
    if common.QUICK or fixtures.fixtures_dir().resolve() != common.FIXTURES.resolve():
        parser.error("Expected the full timing protocol and the checkout's G1 fixtures")
    device = jax.devices("gpu")[0]
    info = jax_ffi.init()
    if (info["engine"] != "g1" or info["commit"] != "ac6f419" or info["dirty"]
            or info["timestep"] != 0.005 or info["com_body"] != "torso_link"):
        raise ValueError("Expected the pinned G1 tree engine and training fixture")
    print(f"NablaEngine {info['commit']} {info['key']} on {device.device_kind}, 4 ticks, 10 iterations")
    cases = args.cases.split(",")
    for name in cases:
        capture(name, args.worlds, args.output, device)
    packages = ("jax", "jaxlib", "jax-cuda12-plugin", "jax-cuda12-pjrt", "mujoco", "numpy",
                "nvidia-cuda-runtime-cu12", "nvidia-cuda-nvcc-cu12", "nvidia-cublas-cu12")
    settings = {"cases": args.cases, "free_seed": 0, "library_sha256": digest(info["path"]),
                "vjp.clamp_kv": 1, "vjp.normal": 0, "tolerance": fixtures.load_model()[0].opt.tolerance,
                "tape.implicit": "lower-packed-f32-v1"}
    for key in ("version", "commit", "key", "arch", "engine", "forward", "forward_defines",
                "maxcon", "nefc", "timestep", "consts_sha256", "clamp_implicit", "elliptic"):
        settings[f"nabla.{key}"] = info[key]
    if args.read_stages:
        import nabla_stages
        nabla_stages.read_stages(info, args.worlds, args.output, cases)
        for case in cases:
            nabla_stages.newton_prefixes(args.output / case, args.worlds, device)
        settings.update({"split.geometry": "active-J16-v1", "split.stages": "qsm-qacc0-D-aref-v1",
                         "split.newton": "two-H-qa-qadv-v2",
                         "split.adapter_sha256": digest(nabla_stages.__file__)})
    # The external reference can be replayed in a separate, shared-learner
    # benchmark. Export the exact constant block passed to this library.
    model = args.output / "model"
    model.mkdir()
    packed = model / "constants.bin"
    np.asarray(jax_ffi._STATE["consts"], dtype="<f4").tofile(packed)
    if digest(packed) != info["consts_sha256"]:
        raise ValueError("Exported constants differ from the forward library")
    provenance(args.output, args.worlds, device.device_kind, __file__, packages, settings)


if __name__ == "__main__":
    main()
