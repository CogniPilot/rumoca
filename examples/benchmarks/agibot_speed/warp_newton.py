"""Capture the sparse Newton solver boundary for SONIC 089."""

import argparse
from collections import defaultdict
from contextlib import nullcontext
import json
from pathlib import Path
from time import perf_counter_ns
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import smooth, solver
from mujoco_warp._src.types import (
    ConeType,
    ConstraintType,
    DeterminismType,
    DisableBit,
    IntegratorType,
    OverflowType,
    SolverType,
    TrnType,
)
import numpy as np
import warp as wp

from free_prefix_reference import FORCE_MODEL, MODEL_FIELDS, STATE_FIELDS
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state, start_state
from warp_newton_collision import Collision, attachment_frames
from warp_newton_contacts import ContactRows

STATE_INPUTS = ("ne", "nf", "nl", "nefc", "M", "qfrc_smooth", "qacc_smooth", "qacc_warmstart")
ROW_INPUTS = (
    "type", "id", "J_rownnz", "J_rowadr", "J_colind", "J", "D", "aref", "frictionloss",
    "jtdaj_adr", "jtdaj_nrow", "jtdaj_nblock",
)
STATE_OUTPUTS = ("qacc", "qfrc_constraint", "solver_niter")
ROLLOUT_STATE = ("qpos", "qvel", "qacc_warmstart", "time", "overflow")
LEGACY_BATCH_WORLDS = 24
ROW_OUTPUTS = ("Ma", "force", "state")
ACTUATION_INPUTS = ("ctrl", "qfrc_applied", "qfrc_bias", "qfrc_passive", "qfrc_gravcomp")
ACTUATION_OUTPUTS = (
    "actuator_length", "actuator_velocity", "actuator_force", "qfrc_actuator",
    "actuator_moment", "moment_rownnz", "moment_rowadr", "moment_colind",
)
DYNAMICS_OUTPUTS = STATE_FIELDS[1:-1] + (
    "cvel", "cdof_dot", "cacc", "cfrc_int", "qfrc_spring", "qfrc_damper",
)


def host_fields(owner, names):
    return {name: getattr(owner, name)[0:1].numpy()[0] for name in names}


def batch_values(data, worlds, step):
    result = {f"batch_euler_output_{name}": getattr(data, name)[:worlds].numpy()
              for name in ROLLOUT_STATE}
    overflow = result["batch_euler_output_overflow"]
    flagged = np.flatnonzero(overflow)
    if flagged.size:
        lane = flagged[0]
        raise RuntimeError(f"Warp overflow {overflow[lane]} at substep {step}, world {lane}")
    for name in ("ctrl", "ne", "nf", "nl", "nefc", *STATE_OUTPUTS):
        result[f"batch_{name}"] = getattr(data, name)[:worlds].numpy()
    result["batch_contact_count"] = contact_counts(data, worlds)
    return result


def contact_counts(data, worlds):
    count = int(data.nacon.numpy()[0])
    if not 0 <= count <= data.naconmax:
        raise RuntimeError("Invalid contact count in rollout")
    ids = data.contact.worldid.numpy()[:count]
    if np.any(ids < 0) or np.any(ids >= data.nworld):
        raise RuntimeError("Invalid contact world in rollout")
    return np.bincount(ids, minlength=worlds)[:worlds].astype("<i4")


def gradient_values(phase, gradient, squared, width, worlds):
    # The Cholesky buffer has extra lanes after the live DOFs.
    return {f"batch_{phase}_grad": gradient[:worlds].numpy()[:, :width].copy(),
            f"batch_{phase}_grad_dot": squared[:worlds].numpy()}


def initial_hessian_kernel(model):
    # MuJoCo Warp 4.1.0 solver._update_gradient sizes the noncompact sparse
    # launch before selecting the deterministic variant with record storage.
    elliptic = model.opt.cone == ConeType.ELLIPTIC
    condim = max(3, int(model.nmaxcondim)) if elliptic else 3
    block = solver._JTDAJ_THREADS_PER_GROUP if elliptic else model.block_dim.update_gradient_JTDAJ_sparse
    discrete = model.opt.integrator == IntegratorType.DISCRETE
    return solver._JTDACJ_sparse(False, model.opt.cone, condim, block, 0, discrete, False)


def force_transpose_threads(model, data):
    # Match MuJoCo Warp 4.1.0 solver._update_qfrc_constraint_blocks on the reference GPU.
    deterministic = bool(model.opt.deterministic & DeterminismType.ATOMICS)
    probe = solver._update_constraint_init_qfrc_constraint_blocks(False, 32, int(deterministic), deterministic)
    device = data.qacc.device
    suggested, _ = wp.get_suggested_block_size(probe, device)
    resident = solver.efc_threads_per_world(data.nworld, data.njmax, device, probe, num_waves=1)
    return max(1, min(suggested, resident))


def check_hessian_workspace(model, data):
    """Check the pinned stock reference's byte-array shape limit before timing."""
    from warp._src import context, deterministic

    kernels = (initial_hessian_kernel(model), solver._update_gradient_h_incremental_sparse(False))
    groups = [solver._jtdaj_groups_per_world(1, 2**31 - 1, k) for k in kernels]
    lanes = solver._JTDAJ_THREADS_PER_GROUP
    support = int(model.max_efc_J_rownnz)
    records = ((support * (support + 1) // 2 + lanes - 1) // lanes) * lanes
    size = context.runtime.core.wp_deterministic_sort_reduce_workspace_size
    dtype = deterministic.warp_scalar_type_to_id(wp.float32)

    def required(worlds):
        slots = [min(data.njmax, max(1, total // worlds)) for total in groups]
        rows = max(s * ((data.njmax + s - 1) // s) for s in slots)
        return size(worlds * rows * records, deterministic.REDUCE_OP_ADD, dtype, 1,
                    int(wp.DeterministicMode.RUN_TO_RUN))

    # Occupancy changes introduce jumps in both directions. Check all batch sizes.
    limit = np.iinfo(np.int32).max
    maximum = max(n for n in range(1, 8193) if required(n) <= limit)
    needed = required(data.nworld)
    print(f"Warp Hessian workspace: {needed} bytes, at most {maximum} worlds by array shape")
    if needed > limit:
        raise ValueError(f"{data.nworld} worlds exceed Warp's signed 32-bit workspace dimension")


def capture_euler_step(gpu_model, data, trace, batch_worlds):
    """Capture the consumer of the live final Newton mass product."""
    before = host_fields(data, ("qpos", "qvel", "time"))
    previous_steps = len(trace)
    factor_solve = smooth.factor_solve_i

    def record_integration(m, d, mass, factor, diagonal, output, rhs, *args, **kwargs):
        factor_solve(m, d, mass, factor, diagonal, output, rhs, *args, **kwargs)
        if rhs is d.efc.Ma:
            if batch_worlds:
                trace[-1]["batch_euler_step_acceleration"] = output[:batch_worlds].numpy()
            trace[-1].update({
                "euler_damped_mass": mass[0:1].numpy()[0],
                "euler_step_acceleration": output[0:1].numpy()[0],
                "euler_input_overflow": d.overflow[0:1].numpy()[0],
            })

    with patch.object(smooth, "factor_solve_i", record_integration):
        mjw.step(gpu_model, data)
    if len(trace) != previous_steps + 1 or "euler_step_acceleration" not in trace[-1]:
        raise RuntimeError("Expected one Newton solve followed by the damping-adjusted Euler solve")
    trace[-1].update({f"euler_input_{name}": value for name, value in before.items()})
    trace[-1].update({f"euler_output_{name}": value for name, value in
                     host_fields(data, ("qpos", "qvel", "time", "overflow", "qacc_warmstart")).items()})
    if batch_worlds:
        trace[-1].update(batch_values(data, batch_worlds, previous_steps))


def capture(model, initial, worlds, deterministic=False, post_line_gradient=False, euler=False,
            motor_seed=None, contact_rows=False, collision=False, batch_worlds=0, policy_factory=None):
    if not 0 <= batch_worlds <= worlds or (policy_factory and batch_worlds != worlds):
        raise ValueError("Expected one policy trajectory per training world")
    with wp.ScopedDevice("cuda:0"):
        gpu_model, data = gpu_data(model, initial, worlds)
        if not gpu_model.is_sparse or gpu_model.opt.solver != SolverType.NEWTON:
            raise RuntimeError("Expected the sparse Newton fixture")
        if deterministic and policy_factory and post_line_gradient:
            check_hessian_workspace(gpu_model, data)
        implicit = gpu_model.opt.integrator == IntegratorType.IMPLICITFAST
        if euler and implicit:
            # With fixed-gain, unbiased torque motors the only velocity derivative
            # in this robot's implicitfast solve is the diagonal joint damping.
            if (gpu_model.body_freeadr.size or gpu_model.ntendon or gpu_model.nflex
                    or gpu_model.opt.disableflags & DisableBit.DAMPER
                    or np.any(model.actuator_damping) or np.any(model.actuator_dampingpoly)
                    or np.any(model.actuator_trntype != TrnType.JOINT)
                    or np.any(model.actuator_gaintype) or np.any(model.actuator_biastype)
                    or np.any(model.actuator_dyntype) or model.opt.density or model.opt.viscosity):
                raise RuntimeError("Expected the rigid direct-motor SONIC 089 implicitfast fixture")
        elif euler and gpu_model.opt.integrator != IntegratorType.EULER:
            raise RuntimeError("Expected Euler or the pinned implicitfast integrator")
        if euler and np.any(data.xfrc_applied.numpy()):
            raise RuntimeError("Expected no external body wrenches in the Euler capture")
        if deterministic:
            gpu_model.opt.deterministic = DeterminismType.ALL
        trace = []
        cached_factors = []
        original = solver._solve
        original_product = solver._mul_m_compact_aware
        original_jacobian = solver._mul_jac_vec
        original_factorization = solver._cholesky_factorize_solve
        original_iteration = solver._solver_iteration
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
                if batch_worlds:
                    hessian.update(gradient_values("initial", context.grad, context.grad_dot,
                                                   model.nv, batch_worlds))
                hessian["initial_state"] = d.efc.state[0:1].numpy()[0]
                hessian["initial_force"] = d.efc.force[0:1].numpy()[0]
                hessian["initial_qfrc_constraint"] = d.qfrc_constraint[0:1].numpy()[0]
                original_factorization(m, d, context, **kwargs)
                hessian.update({f"initial_{name}": values for name, values in
                                host_fields(context, ("hfactor", "search", "search_dot", "newton_decrement")).items()})
            else:
                first_update = post_line_gradient and "post_line_grad" not in hessian
                cached_world = None
                if post_line_gradient and kwargs.get("skip_unchanged") and len(cached_factors) < STEPS:
                    before = (context.state_changed_count.numpy() > 0) & (context.quad_changed_count.numpy() == 0)
                    candidates = np.flatnonzero(before & ~context.done.numpy())
                    if candidates.size:
                        cached_world = int(candidates[0])
                        cached = {"factor": context.hfactor[cached_world:cached_world + 1].numpy()[0],
                                  "grad": context.grad[cached_world:cached_world + 1].numpy()[0]}
                if first_update:
                    fields = ("grad", "grad_dot", "grad_scale", "newton_decrement",
                              "search_unchanged", "state_changed_count")
                    hessian.update({f"post_line_{name}": values for name, values in host_fields(context, fields).items()})
                    hessian["post_line_qfrc_constraint"] = d.qfrc_constraint[0:1].numpy()[0]
                    hessian["post_line_h"] = context.h[0:1].numpy()[0]
                    hessian["post_line_quad_changed_count"] = context.quad_changed_count[0:1].numpy()[0]
                original_factorization(m, d, context, **kwargs)
                if cached_world is not None:
                    for name in ("search", "search_dot", "newton_decrement"):
                        cached[name] = getattr(context, name)[cached_world:cached_world + 1].numpy()[0]
                    cached_factors.append(cached)
                if first_update:
                    fields = ("hfactor", "search", "search_dot", "newton_decrement")
                    hessian.update({f"post_line_solved_{name}": values
                                    for name, values in host_fields(context, fields).items()})

        def record_iteration(m, d, ctx, nsolving, **kwargs):
            result = original_iteration(m, d, ctx, nsolving, **kwargs)
            if post_line_gradient and "post_line_done" not in hessian:
                hessian["post_line_done"] = ctx.done[0:1].numpy()[0]
                hessian["post_line_niter"] = d.solver_niter[0:1].numpy()[0]
                hessian["post_line_overflow"] = d.overflow[0:1].numpy()[0]
            return result

        contact_trace = ContactRows(gpu_model, data, batch_worlds or LEGACY_BATCH_WORLDS) if contact_rows else None
        collision_trace = Collision(gpu_model, data) if collision else None

        def record(m, d, context, compact=False):
            if compact or m is not gpu_model or d is not data:
                raise RuntimeError("Unrecognized Newton execution route")
            inputs = host_fields(d, STATE_INPUTS)
            inputs.update(host_fields(d.efc, ROW_INPUTS))
            inputs.update(host_fields(d, ("dof_frictionadr",)))
            if euler:
                inputs.update(host_fields(d, ACTUATION_INPUTS + ACTUATION_OUTPUTS))
                inputs.update({name: value.ravel() for name, value in
                               host_fields(d, DYNAMICS_OUTPUTS).items()})
            if contact_trace:
                inputs.update(contact_trace.snapshot(d, inputs))
            if collision_trace:
                inputs.update(collision_trace.snapshot(d, batch_worlds))
            product.clear()
            hessian.clear()
            with (
                patch.object(solver, "_mul_m_compact_aware", record_product),
                patch.object(solver, "_mul_jac_vec", record_jacobian),
                patch.object(solver, "_cholesky_factorize_solve", record_factorization),
                patch.object(solver, "_solver_iteration", record_iteration),
            ):
                original(m, d, context, compact=compact)
            if len(product) != 6:
                raise RuntimeError(f"Incomplete initial Newton products: {sorted(product)}")
            outputs = host_fields(d, STATE_OUTPUTS)
            if batch_worlds:
                outputs.update(gradient_values("final", context.grad, context.grad_dot, model.nv, batch_worlds))
            outputs.update(host_fields(d.efc, ROW_OUTPUTS))
            if "initial_search" not in hessian:
                raise RuntimeError("Missing initial Newton factorization")
            if post_line_gradient and "post_line_grad" not in hessian:
                raise RuntimeError("Missing first gradient rebuild boundary")
            trace.append(dict(inputs, **outputs, **product, **hessian))

        collision_record = collision_trace.record() if collision_trace else nullcontext()
        policy = policy_factory(data) if policy_factory else None
        signals = defaultdict(list)
        with patch.object(solver, "_solve", record), collision_record:
            rng = None if motor_seed is None else np.random.default_rng(motor_seed)
            for step in range(STEPS):
                if policy:
                    policy.drive(step)
                elif rng is not None and step % 4 == 0:
                    signed = rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)
                    wp.copy(data.ctrl, wp.array(signed, device=data.ctrl.device))
                if euler:
                    capture_euler_step(gpu_model, data, trace, batch_worlds)
                else:
                    mjw.step(gpu_model, data)
                if policy:
                    policy.read(signals, step)
        if len(trace) != STEPS:
            raise RuntimeError(f"Expected {STEPS} Newton solves, recorded {len(trace)}")
        # The stage probes use 24 scalar snapshots. Keep the same live plant
        # and policy for the rest of a longer episode, recording only batch data.
        if policy:
            ticks = 4 * policy.noise.shape[0]
            if ticks > STEPS:
                graph, temporaries = capture_audit_step(gpu_model, data, trace[0]["initial_grad"].size)
                for step in range(STEPS, ticks):
                    policy.drive(step)
                    wp.capture_launch(graph)
                    trace.append(batch_snapshot(data, step, temporaries))
                    policy.read(signals, step)
            policy.close()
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
            "initial_hessian_slots": solver._jtdaj_groups_per_world(
                data.nworld, data.njmax, initial_hessian_kernel(gpu_model)),
            "force_transpose_threads": force_transpose_threads(gpu_model, data),
            "deterministic": bool(deterministic),
        }
        if euler:
            options["implicitfast"] = implicit
            for name, dtype in (MODEL_FIELDS | FORCE_MODEL).items():
                values = getattr(gpu_model, name).numpy().astype(dtype, copy=False)
                if dtype == "<f4":
                    if values.shape[0] != 1:
                        raise RuntimeError(f"Expected one model instance for {name}")
                    values = values[0]
                topology[name] = values
            topology["gravity"] = gpu_model.opt.gravity.numpy()[0]
            topology["euler_timestep"] = gpu_model.opt.timestep.numpy()
            topology["euler_warn_badqacc"] = bool(int(gpu_model.opt.warn_overflow) & OverflowType.BADQACC)
        if contact_trace:
            topology.update(contact_trace.constants)
        if collision_trace:
            topology.update(collision_trace.constants)
        if post_line_gradient:
            update = solver._update_gradient_h_incremental_sparse(False)
            options["post_line_hessian_slots"] = solver._jtdaj_groups_per_world(worlds, data.njmax, update)
            options["post_line_hessian_support"] = int(gpu_model.max_efc_J_rownnz)
        if cached_factors:
            options["cached_factor_count"] = len(cached_factors)
        if motor_seed is not None:
            options["motor_seed"] = motor_seed
        if policy:
            topology.update(policy_weights=policy.weights, policy_noise=policy.noise)
            topology.update({name: np.stack(values) for name, values in signals.items()})
    cached_fields = {}
    if cached_factors:
        for name in cached_factors[0]:
            values = np.stack([case[name] for case in cached_factors])
            padded = np.zeros((STEPS, *values.shape[1:]), dtype=values.dtype)
            padded[:len(values)] = values
            cached_fields[f"cached_factor_{name}"] = padded
    probes = trace[:STEPS]
    snapshots = {name: np.stack([step[name] for step in (trace if name.startswith("batch_") else probes)])
                 for name in probes[0]}
    return snapshots | topology | cached_fields, options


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


def capture_audit_step(engine, data, gradient_width):
    """Retain solver temporaries only in the untimed graph."""
    acceleration = wp.empty_like(data.qacc)
    gradient_shape = (data.nworld, gradient_width)
    gradients = {phase: (wp.empty(gradient_shape, dtype=wp.float32), wp.empty_like(data.time))
                 for phase in ("initial", "final")}
    factor_solve = smooth.factor_solve_i
    solve = solver._solve
    update = solver._update_gradient
    solves = 0
    initial = False

    def save_initial(m, d, ctx, *args, **kwargs):
        nonlocal initial
        update(m, d, ctx, *args, **kwargs)
        if not initial:
            wp.copy(gradients["initial"][0], ctx.grad)
            wp.copy(gradients["initial"][1], ctx.grad_dot)
            initial = True

    def save_final(m, d, ctx, *args, **kwargs):
        solve(m, d, ctx, *args, **kwargs)
        wp.copy(gradients["final"][0], ctx.grad)
        wp.copy(gradients["final"][1], ctx.grad_dot)

    def snapshot(m, d, mass, factor, diagonal, output, rhs, *args, **kwargs):
        nonlocal solves
        factor_solve(m, d, mass, factor, diagonal, output, rhs, *args, **kwargs)
        if rhs is d.efc.Ma:
            wp.copy(acceleration, output)
            solves += 1

    with (patch.object(smooth, "factor_solve_i", snapshot),
          patch.object(solver, "_solve", save_final),
          patch.object(solver, "_update_gradient", save_initial),
          wp.ScopedCapture() as capture):
        mjw.step(engine, data)
    if solves != 1 or not initial:
        raise RuntimeError("Missing gradient or damping-adjusted solve in the captured Warp step")
    return capture.graph, (acceleration, gradients)


def batch_snapshot(data, step, temporaries):
    values = batch_values(data, data.nworld, step)
    values.update({f"batch_{name}": value for name, value in attachment_frames(data, data.nworld).items()})
    if temporaries is not None:
        acceleration, gradients = temporaries
        values["batch_euler_step_acceleration"] = acceleration.numpy()
        for phase, (gradient, squared) in gradients.items():
            values.update(gradient_values(phase, gradient, squared, data.qvel.shape[1], data.nworld))
    return values


def audit_step(data, policy, expected, step, *, throughput_only=False, temporaries=None, workload=None):
    if policy and policy.status.numpy().any():
        raise RuntimeError(f"Stock Warp policy failed at substep {step}")
    if throughput_only:
        attachment_frames(data, data.nworld)
        if (data.overflow.numpy().any() or not np.isfinite(data.qpos.numpy()).all()
                or not np.isfinite(data.qvel.numpy()).all()
                or not np.isfinite(data.qacc.numpy()).all()
                or not np.array_equal(data.time.numpy(), expected["batch_euler_output_time"][step])):
            raise RuntimeError(f"Invalid Warp training control state at substep {step}")
        if workload is not None:
            workload["solver_niter"].append(data.solver_niter.numpy())
            workload["contact_count"].append(contact_counts(data, data.nworld))
            workload["nefc"].append(data.nefc.numpy())
        return
    for key, value in batch_snapshot(data, step, temporaries).items():
        target = expected[key][step]
        if target.shape != value.shape or target.dtype != value.dtype or not np.isfinite(value).all():
            raise RuntimeError(f"Invalid Warp graph output at substep {step} in {key}")
        if temporaries is not None:
            target[...] = value
        elif not np.array_equal(value.view(np.uint32), target.view(np.uint32)):
            raise RuntimeError(f"Stock Warp graph differs at substep {step} in {key}")


def time_reference(model, initial, trace, samples, policy_factory=None, update_factory=None,
                   *, worlds, mode=DeterminismType.ALL, training_updates=1):
    """Time uninstrumented stock Warp graph submissions after checking every world."""
    decisions = int(trace["rollout_decisions"])
    ticks = 4 * decisions
    throughput_only = mode != DeterminismType.ALL
    label = "Default" if mode == DeterminismType.NONE else "CONTACTS | CONSTRAINT"
    if training_updates > 1 and (throughput_only or not update_factory):
        raise ValueError("Multiple updates require a deterministic PPO comparison")
    with wp.ScopedDevice("cuda:0"):
        engine, data = gpu_data(model, initial, worlds)
        if data.nworld != worlds or trace["batch_ctrl"].shape != (ticks, *data.ctrl.shape):
            raise ValueError("Expected one actuator vector per step and training world")
        if throughput_only:
            if engine.opt.deterministic != DeterminismType.NONE:
                raise RuntimeError("Unexpected MuJoCo Warp 4.1 determinism default")
            # Warm the separate non-deterministic kernels outside capture and timing.
            engine.opt.deterministic = mode
            mjw.step(engine, data)
            wp.synchronize()
            engine, data = gpu_data(model, initial, worlds)
        engine.opt.deterministic = mode
        reset = [(getattr(data, key), wp.clone(getattr(data, key))) for key in ROLLOUT_STATE]
        controls = [wp.array(row, device=data.ctrl.device) for row in trace["batch_ctrl"]]
        policy = policy_factory(data) if policy_factory else None
        learner = update_factory(policy) if update_factory else None
        drives = {}
        transitions = {}
        if policy:
            for i in (1, *range(0, ticks, 4)):
                with wp.ScopedCapture() as drive:
                    policy.drive(i)
                    if learner and i % 4 == 0:
                        learner.collect(i // 4, False)
                drives[i] = drive.graph
            for decision in range(decisions):
                with wp.ScopedCapture() as after:
                    policy.gather()
                    if learner:
                        learner.collect(decision, True)
                transitions[decision] = after.graph
        with wp.ScopedCapture() as capture_graph:
            mjw.step(engine, data)

        episodes = learner.episodes(reset, training_updates) if learner else [(None, None)]
        references = [trace]
        audit_graph, temporaries = capture_graph.graph, None
        if training_updates > 1:
            audit_graph, temporaries = capture_audit_step(engine, data, trace["initial_grad"].shape[1])
            trace["training_updates"] = np.int64(training_updates)
            for _ in range(1, training_updates):
                references.append({name: np.empty_like(value) for name, value in trace.items()
                                   if name.startswith("batch_")})

        workload = defaultdict(list) if throughput_only else None
        elapsed = []
        for sample in range(samples + 1):
            for dst, src in reset:
                wp.copy(dst, src)
            if learner:
                learner.reset()
            wp.synchronize()
            start = perf_counter_ns()
            for index, (boundary, update) in enumerate(episodes):
                # The original trace already includes episode zero's acceleration.
                # Warm the timed physics graph itself before auditing extra episodes.
                record = not sample and index > 0
                physics = audit_graph if record else capture_graph.graph
                if boundary is not None:
                    wp.capture_launch(boundary)
                for step, control in enumerate(controls):
                    if policy:
                        wp.capture_launch(drives[step if step % 4 == 0 else 1])
                    else:
                        wp.copy(data.ctrl, control)
                    wp.capture_launch(physics)
                    if policy and step % 4 == 3:
                        wp.capture_launch(transitions[step // 4])
                    if not sample:
                        audit_step(data, policy, references[index], step, throughput_only=throughput_only,
                                   temporaries=temporaries if record else None, workload=workload)
                if update is not None:
                    wp.capture_launch(update)
                    if not sample:
                        history = {"policy_noise": trace["policy_noise"]} if throughput_only else references[index]
                        learner.check_history(history)
                    if not sample and training_updates > 1:
                        learner.check(references[index])
            wp.synchronize()
            duration = perf_counter_ns() - start
            if learner:
                # Throughput controls use unordered atomic sums. Keep their numerical
                # results out of the exact deterministic comparison archive.
                learner.check({} if throughput_only else references[-1])
                if throughput_only and (learner.done.numpy().any() or
                                      np.array_equal(policy.w.numpy(), learner.old.numpy())):
                    raise RuntimeError("Unexpected terminal state or unchanged Warp control policy")
            if sample:
                audit_step(data, policy, references[-1], ticks - 1, throughput_only=throughput_only)
                elapsed.append(duration)
                if throughput_only:
                    print(f"{label} Warp sample {sample}: {duration / 1e6:.6f} ms, throughput only")
                else:
                    print(f"Warp rollout sample {sample}: {duration / 1e6:.6f} ms, final state verified")
        if throughput_only:
            for name, rows in workload.items():
                actual, expected = np.stack(rows), trace[f"batch_{name}"]
                changed = np.count_nonzero(actual != expected)
                print(f"Warp warmup {name} totals, {label} {actual.sum()}, deterministic {expected.sum()}, "
                      f"different in {changed}/{expected.size} world-steps")
        for index, episode in enumerate(references[1:], 1):
            trace.update({f"update_{index}_{key}": value for key, value in episode.items()
                          if key != "ppo_epochs"})
        if learner:
            learner.kernel.close()
        if policy:
            policy.close()
    return np.asarray(elapsed, dtype="<u8")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("scene", choices=("free", "collision", "self-contact"))
    parser.add_argument("output", type=Path)
    parser.add_argument("--worlds", type=int, default=1024)
    parser.add_argument("--deterministic", action="store_true")
    parser.add_argument("--post-line-gradient", action="store_true",
                        help="Capture the first iteration before the next factorization or cached solve.")
    parser.add_argument("--euler", action="store_true", help="Capture the damping solve and accepted next state.")
    parser.add_argument("--implicitfast", action="store_true",
                        help="Use Warp implicitfast for the rigid direct-motor damping comparison.")
    parser.add_argument("--motor-seed", type=int, help="Hold seeded motor commands for four substeps.")
    parser.add_argument("--contact-rows", action="store_true", help="Capture inputs to the rigid contact rows.")
    parser.add_argument("--collision", action="store_true", help="Capture live geometry and broadphase candidates.")
    parser.add_argument("--rollout-batch", action="store_true",
                        help="Record all timed rollout worlds or up to 24 worlds in untimed traces.")
    parser.add_argument("--timing-samples", type=int,
                        help="Measure stock Warp for cargo xtask's paired physics comparison.")
    parser.add_argument("--policy-build", type=Path,
                        help="Run the same Modelica actor and actuators on stock Warp.")
    parser.add_argument("--rollout-decisions", type=int, choices=(6, 24), default=6,
                        help="Continuous policy decisions per rollout, four physics ticks each.")
    parser.add_argument("--ppo-epochs", type=int, help="Run the compiled full-batch update after collection.")
    parser.add_argument("--training-updates", type=int, default=1,
                        help="Consecutive PPO updates per sample, each with a fresh rollout.")
    parser.add_argument("--time-default", action="store_true",
                        help="Also measure stock Warp with its default unordered reductions.")
    parser.add_argument("--time-ordered", action="store_true",
                        help="Also keep Warp contact and constraint order with ordinary atomics.")
    args = parser.parse_args()
    if args.worlds < 1:
        parser.error("--worlds must be positive")
    if args.contact_rows and not args.euler:
        parser.error("--contact-rows requires --euler")
    if args.implicitfast and not args.euler:
        parser.error("--implicitfast requires --euler to capture the damping solve")
    if args.collision and not args.contact_rows:
        parser.error("--collision requires --contact-rows")
    if args.rollout_batch and (not args.collision or args.motor_seed is None):
        parser.error("--rollout-batch requires --collision and --motor-seed")
    if args.timing_samples is not None and (args.timing_samples < 1 or not args.rollout_batch
                                            or not args.deterministic):
        parser.error("Timing requires a positive sample count and deterministic rollout worlds")
    if args.policy_build and not args.timing_samples:
        parser.error("Use cargo xtask to supply policy inputs for paired timing")
    if args.rollout_decisions == 24 and not args.policy_build:
        parser.error("--rollout-decisions 24 requires --policy-build")
    if args.ppo_epochs is not None and (not args.policy_build or args.ppo_epochs < 1):
        parser.error("PPO requires --policy-build and a positive epoch count")
    if args.training_updates < 1:
        parser.error("--training-updates must be positive")
    if args.training_updates > 1 and (not args.ppo_epochs or not args.deterministic or args.time_default):
        parser.error("Multiple training updates require deterministic PPO without --time-default")
    if args.ppo_epochs and args.ppo_epochs * args.training_updates > np.iinfo(np.int32).max:
        parser.error("The final PPO epoch exceeds the Adam iteration range")
    if args.time_default and not args.ppo_epochs:
        parser.error("Default Warp throughput requires a paired PPO update")
    if args.time_ordered and not args.time_default:
        parser.error("--time-ordered requires --time-default")
    check_gpu_versions()
    model = load(args.xml.resolve())
    initial = self_contact_state(model) if args.scene == "self-contact" else start_state(model, args.scene)
    if args.implicitfast:
        import mujoco

        model.opt.integrator = mujoco.mjtIntegrator.mjINT_IMPLICITFAST
    policy_factory = None
    update_factory = None
    if args.policy_build:
        from functools import partial
        from warp_newton_policy import WarpPolicy, WarpUpdate, update_kernel

        policy_factory = partial(WarpPolicy, args.policy_build, args.output.parent, model,
                                 decisions=args.rollout_decisions)
        if args.ppo_epochs:
            with wp.ScopedDevice("cuda:0"):
                update_kernel(args.policy_build, args.rollout_decisions).close()
            update_factory = partial(WarpUpdate, build=args.policy_build, epochs=args.ppo_epochs)
    batch_worlds = 0
    if args.rollout_batch:
        batch_worlds = args.worlds if args.timing_samples else min(args.worlds, LEGACY_BATCH_WORLDS)
    trace, options = capture(model, initial, args.worlds, args.deterministic,
                             args.post_line_gradient, args.euler, None if policy_factory else args.motor_seed,
                             args.contact_rows, args.collision, batch_worlds, policy_factory)
    trace["rollout_decisions"] = np.int64(args.rollout_decisions)
    summary = verify(trace)
    if args.timing_samples:
        trace["warp_ns"] = time_reference(model, initial, trace, args.timing_samples,
                                          policy_factory, update_factory, worlds=args.worlds,
                                          training_updates=args.training_updates)
        if args.time_ordered:
            trace["warp_ordered_ns"] = time_reference(
                model, initial, trace, args.timing_samples, policy_factory, update_factory,
                worlds=args.worlds, mode=DeterminismType.CONTACTS | DeterminismType.CONSTRAINT)
        if args.time_default:
            trace["warp_default_ns"] = time_reference(model, initial, trace, args.timing_samples,
                                                      policy_factory, update_factory, worlds=args.worlds,
                                                      mode=DeterminismType.NONE)
    with args.output.open("xb") as archive:
        np.savez_compressed(archive, **trace, **options)
    print(json.dumps({
        "worlds": args.worlds, "sampled_world": 0, "steps": 4 * args.rollout_decisions, "scene": args.scene,
        **options, **summary,
    }))


if __name__ == "__main__":
    main()
