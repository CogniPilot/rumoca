"""Capture the sparse Newton solver boundary for SONIC 089."""

import argparse
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import solver
from mujoco_warp._src.types import ConstraintType, DeterminismType, SolverType
import numpy as np
import warp as wp

from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

STATE_INPUTS = ("ne", "nf", "nl", "nefc", "M", "qfrc_smooth", "qacc_smooth", "qacc_warmstart")
ROW_INPUTS = (
    "type", "id", "J_rownnz", "J_rowadr", "J_colind", "J", "D", "aref", "frictionloss",
    "jtdaj_adr", "jtdaj_nrow", "jtdaj_nblock",
)
STATE_OUTPUTS = ("qacc", "qfrc_constraint", "solver_niter")
ROW_OUTPUTS = ("Ma", "force", "state")


def host_fields(owner, names):
    return {name: getattr(owner, name)[0:1].numpy()[0] for name in names}


def capture(model, initial, worlds, deterministic=False):
    with wp.ScopedDevice("cuda:0"):
        gpu_model, data = gpu_data(model, initial, worlds)
        if not gpu_model.is_sparse or gpu_model.opt.solver != SolverType.NEWTON:
            raise RuntimeError("Expected the sparse Newton fixture")
        if deterministic:
            gpu_model.opt.deterministic = DeterminismType.ALL
        trace = []
        original = solver._solve
        original_product = solver._mul_m_compact_aware
        original_jacobian = solver._mul_jac_vec
        original_factorization = solver._cholesky_factorize_solve
        product = {}
        hessian = {}

        def record_product(m, d, context, result, vec, skip):
            original_product(m, d, context, result, vec, skip)
            if result is data.efc.Ma and "Ma_initial" not in product:
                product["Ma_initial"] = result[0:1].numpy()[0]
                product["Ma_initial_vector"] = vec[0:1].numpy()[0]

        def record_jacobian(m, d, context, vec, out, skip, subtract_aref=False):
            original_jacobian(m, d, context, vec, out, skip, subtract_aref=subtract_aref)
            if subtract_aref and "Jaref_initial" not in product:
                product["Jaref_initial"] = out[0:1].numpy()[0]
                product["Jaref_initial_vector"] = vec[0:1].numpy()[0]
                # Replay the non-subtracting variant on the same prepared input
                # without touching the solver's buffers.
                raw = wp.empty_like(out)
                original_jacobian(m, d, context, vec, raw, skip)
                product["Jx_initial"] = raw[0:1].numpy()[0]
                product["Jx_initial_vector"] = product["Jaref_initial_vector"]

        def record_factorization(m, d, context, **kwargs):
            if not hessian:
                hessian.update({f"initial_{name}": values for name, values in
                                host_fields(context, ("h", "grad", "Jaref", "grad_dot", "inertia_scale")).items()})
                hessian["initial_state"] = d.efc.state[0:1].numpy()[0]
                hessian["initial_force"] = d.efc.force[0:1].numpy()[0]
                hessian["initial_qfrc_constraint"] = d.qfrc_constraint[0:1].numpy()[0]
                original_factorization(m, d, context, **kwargs)
                hessian.update({f"initial_{name}": values for name, values in
                                host_fields(context, ("hfactor", "search", "search_dot", "newton_decrement")).items()})
            else:
                original_factorization(m, d, context, **kwargs)

        def record(m, d, context, compact=False):
            if compact or m is not gpu_model or d is not data:
                raise RuntimeError("Unrecognized Newton execution route")
            inputs = host_fields(d, STATE_INPUTS)
            inputs.update(host_fields(d.efc, ROW_INPUTS))
            inputs.update(host_fields(d, ("dof_frictionadr",)))
            product.clear()
            hessian.clear()
            with (
                patch.object(solver, "_mul_m_compact_aware", record_product),
                patch.object(solver, "_mul_jac_vec", record_jacobian),
                patch.object(solver, "_cholesky_factorize_solve", record_factorization),
            ):
                original(m, d, context, compact=compact)
            if len(product) != 6:
                raise RuntimeError(f"Incomplete initial Newton products: {sorted(product)}")
            outputs = host_fields(d, STATE_OUTPUTS)
            outputs.update(host_fields(d.efc, ROW_OUTPUTS))
            if "initial_search" not in hessian:
                raise RuntimeError("Missing initial Newton factorization")
            trace.append(dict(inputs, **outputs, **product, **hessian))

        with patch.object(solver, "_solve", record):
            for _ in range(STEPS):
                mjw.step(gpu_model, data)
        if len(trace) != STEPS:
            raise RuntimeError(f"Expected {STEPS} Newton solves, recorded {len(trace)}")
        tile, = gpu_model.M_tiles
        topology = {
            "mass_tile_indices": tile.elemid.numpy().reshape(tile.size, tile.size),
            "mass_rowadr": gpu_model.M_rowadr.numpy(),
            "mass_rownnz": gpu_model.M_rownnz.numpy(),
            "mass_product_rowadr": gpu_model.M_mulm_rowadr.numpy(),
            "mass_product_gather": gpu_model.M_mulm_entry.numpy(),
        }
        options = {
            "tolerance": float(gpu_model.opt.tolerance.numpy()[0]),
            "line_tolerance": float(gpu_model.opt.ls_tolerance.numpy()[0]),
            "iteration_limit": int(gpu_model.opt.iterations),
            "line_iteration_limit": int(gpu_model.opt.ls_iterations),
            "row_capacity": data.njmax,
            "deterministic": bool(deterministic),
        }
    return {name: np.stack([step[name] for step in trace]) for name in trace[0]} | topology, options


def verify(trace):
    required = ("qacc", "qfrc_constraint", "Ma", "qfrc_smooth")
    if any(not np.isfinite(trace[name]).all() for name in required):
        raise RuntimeError("Newton capture contains non-finite data")
    residuals = []
    histogram = {}
    for step, rows in enumerate(trace["nefc"]):
        rhs = np.zeros_like(trace["qfrc_constraint"][step], dtype=np.float64)
        for row in range(rows):
            address = trace["J_rowadr"][step, row]
            length = trace["J_rownnz"][step, row]
            indices = trace["J_colind"][step, 0, address:address + length]
            coeffs = trace["J"][step, 0, address:address + length].astype(np.float64)
            np.add.at(rhs, indices, coeffs * trace["force"][step, row])
            kind = ConstraintType(trace["type"][step, row]).name
            histogram[kind] = histogram.get(kind, 0) + 1
        if not np.isfinite(rhs).all():
            raise RuntimeError(f"Non-finite constraint product at step {step + 1}")
        residuals.append(np.linalg.norm(rhs - trace["qfrc_constraint"][step]) / max(1, np.linalg.norm(rhs)))
    error = float(max(residuals))
    if error > 1e-4:
        raise RuntimeError(f"Constraint-force product differs from the captured solver by {error}")
    return {
        "min_rows": int(np.min(trace["nefc"])),
        "max_rows": int(np.max(trace["nefc"])),
        "max_solver_iterations": int(np.max(trace["solver_niter"])),
        "constraint_rows_by_type": histogram,
        "max_constraint_force_product_error": error,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("scene", choices=("free", "collision"))
    parser.add_argument("output", type=Path)
    parser.add_argument("--worlds", type=int, default=1024)
    parser.add_argument("--deterministic", action="store_true")
    args = parser.parse_args()
    if args.worlds < 1:
        parser.error("--worlds must be positive")
    check_gpu_versions()
    model = load(args.xml.resolve())
    trace, options = capture(model, start_state(model, args.scene), args.worlds, args.deterministic)
    summary = verify(trace)
    with args.output.open("xb") as archive:
        np.savez_compressed(archive, **trace, **options)
    print(json.dumps({
        "worlds": args.worlds, "sampled_world": 0, "steps": STEPS, "scene": args.scene,
        **options, **summary,
    }))


if __name__ == "__main__":
    main()
