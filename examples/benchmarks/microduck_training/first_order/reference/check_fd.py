# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Independent local adjoint check via the upstream MuJoCo C BAM model in float64."""

import argparse
import hashlib
import json
from pathlib import Path

import numpy as np

import fixture


def finite_difference(ref, substeps, frame, i, inputs, indices):
    state = {k: np.array(frame["state"][k][i], float) for k in ("qpos", "qvel", "warm", "act")}
    seed = np.array(frame["seed"]["act"][i], float)
    ctrl = np.array(frame["ctrl"][i], float)
    raw = np.array(frame["raw"][i], float)

    def value(coord, offset):
        pars = state.copy()
        if inputs == "raw":
            u = ctrl.copy()
            u[coord] += .5 * (np.tanh(raw[coord] + offset) - np.tanh(raw[coord]))
        else:
            u = ctrl
            pars[inputs] = state[inputs].copy()
            pars[inputs][coord] += offset
        act = ref.step(**pars, ctrl=u, substeps=substeps)[3]
        return seed @ act

    return np.array([[(value(j, h) - value(j, -h)) / (2 * h) for j in indices] for h in (1e-6, 2.5e-7)])


def actuator(model, substeps, frames, groups):
    gradient, full, quarter = {}, {}, {}
    for name, (field, indices) in groups.items():
        gradient[name] = np.vstack([frame["act_only_vjp"][field] for frame in frames])[:, indices]
        full[name], quarter[name] = np.transpose(np.array([finite_difference(model, substeps, frame, i, field, indices)
                                            for frame in frames for i in range(4)]), (1, 0, 2))
    return gradient, full, quarter


def compare(upstream, groups, gradient, full, differences):
    stable = {}
    for name in groups:
        fd = differences[name]
        if not all(np.isfinite(x[name]).all() for x in (gradient, full, differences)):
            raise ValueError(f"nonfinite projection in {name}")
        stable[name] = np.abs(full[name] - fd) <= 1e-4 * np.maximum(np.abs(fd), .01)
    errors = upstream.compare(gradient, differences, stable, groups)
    gates = upstream.GATES["microduck"]
    for name, result in errors.items():
        world = result["world_rel"]
        keep = stable[name]
        delta = np.abs(gradient[name] - differences[name])
        norm = np.linalg.norm(np.where(keep, differences[name], 0), axis=1)
        scale = max(np.max(np.abs(differences[name][keep]), initial=0.), 1e-30)
        err = np.linalg.norm(np.where(keep, delta, 0), axis=1)
        i = int(np.argmax(err / np.maximum(norm, 1e-6 * scale)))
        result["retained"] = int(keep.sum())
        result["max_abs_all"] = float(delta.max())
        result["max_abs_stable"] = float(np.max(delta[keep], initial=0.))
        result["worst_stable"] = dict(frame=i // 4, lane=i % 4, fd_norm=norm[i], diff_norm=err[i])
        result["excluded_rows"] = np.argwhere(~keep)
        result["ok"] = world["n"] > 0 and world["median"] <= gates["one_med"] and world["p90"] <= gates["one_p90"]
        print(name, world, result["worst_stable"], "unstable", result["excluded"])
    return gates, errors


def check(engine, capture, force_iterations, po=None):
    m, _, _, q0, substeps, servo, _, assets = fixture.load(engine)
    import bam_grad_check as upstream
    from nablaengine.actuators import bam

    provenance = json.loads((capture / "provenance.json").read_text())
    if provenance["engine"] != fixture.ENGINE or provenance["assets"] != assets or provenance["mode"] != "projection":
        raise ValueError("expected a projection from the same model and engine")
    source = (capture / "projection.json").read_bytes()
    frames = json.loads(source)["frames"]
    if len(frames) != 8 or any(len(f["raw"]) != 4 for f in frames):
        raise ValueError("expected 8 steps and 4 lanes")
    model = bam.Reference(m, servo)
    if force_iterations:
        # The implicit differential assumes convergence. Leave the measured deployment untouched.
        model.m.opt.tolerance = model.m.opt.ls_tolerance = 0.
    groups = upstream.groups(m)
    groups["raw"] = ("raw", groups.pop("ctrl")[1])
    if po is None:
        gradient, full, differences = actuator(model, substeps, frames, groups)
    else:
        if provenance["po"] != fixture.PO:
            raise ValueError("projection from a different NablaPO revision")
        fixture.packages(fixture.checkout(po, fixture.PO))
        import jax
        jax.config.update("jax_platforms", "cpu")
        jax.config.update("jax_enable_x64", True)
        import complete_fd
        gradient, full, differences = complete_fd.projections(model, substeps, frames, groups, q0)
    gates, errors = compare(upstream, groups, gradient, full, differences)
    opt = model.m.opt
    counts = {k: sum(e[k] for e in errors.values()) for k in ("coords", "retained", "excluded")}
    print("coordinates", counts)
    return dict(ok=all(x["ok"] for x in errors.values()), groups=errors, limits=gates,
                projection="complete" if po else "actuator", counts=counts,
                projection_sha256=hashlib.sha256(source).hexdigest(),
                solver=dict(iterations=opt.iterations, ls_iterations=opt.ls_iterations,
                            tolerance=opt.tolerance, ls_tolerance=opt.ls_tolerance))


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("engine", type=Path)
    p.add_argument("capture", type=Path)
    p.add_argument("out", type=Path)
    p.add_argument("--complete-task", type=Path, metavar="NABLAPO",
                   help="include the full seeded output using this pinned NablaPO checkout")
    p.add_argument("--force-iterations", action="store_true",
                   help="disable early stopping in the CPU differential reference only")
    args = p.parse_args()
    report = check(args.engine, args.capture, args.force_iterations, args.complete_task)
    fixture.dump(args.out, report)
    raise SystemExit(0 if report["ok"] else 1)
