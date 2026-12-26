"""Replay SONIC 089 with Rumoca substituted for both dense inertia solves."""

import argparse
from contextlib import ExitStack
from ctypes import CDLL
import hashlib
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import smooth
from mujoco_warp._src.types import DeterminismType, OverflowType
import numpy as np
import warp as wp

from actuation_warp import ActuationStage, OUTPUT_FIELDS as ACTUATION_FIELDS
from attachment_frames_warp import AttachmentStage, OUTPUT_FIELDS as ATTACHMENT_FIELDS, replace_attachment_parity
from blocked_newton import BlockedNewtonStage
from body_force_warp import BodyForceStage, OUTPUT_FIELDS as BODY_FORCE_FIELDS
from broadphase_warp import BroadphaseStage
from center_of_mass_warp import CenterOfMassStage
from connect_rows_warp import ConnectRowStage
from constraint_force_warp import ConstraintForceStage
from scatter_graph_reference import add_scatter_arguments, open_scatter_stage, validate_scatter_arguments
from contact_jacobian_warp import ContactJacobianStage
from contact_layout_warp import ContactLayoutStage
from contact_order_warp import ContactOrderStage
from contact_warp import ContactRowStage
from convex_support_warp import ConvexSupportStage
from cuda_replay import ClockSolver, Kernel, dimensions, slot_range, write_graph_dot
from euler_warp import EulerStage
from external_wrenches_warp import ExternalWrenchStage, OUTPUT_FIELDS as EXTERNAL_WRENCH_FIELDS, sample_body_wrenches
from inertia_arithmetic import FIXTURE, packed_coordinates
from inertia_warp import CooperativeInertiaStage
import inertial_frames
from inertial_frames_resident import ResidentInertialFrames, replace_inertial_parity
from jacobian_product import JacobianStage
from joint_rows_warp import JointRowStage
from kinematic_branches import BranchSolver
from kinematic_branches_warp import ResidentBranchStage
from line_search_warp import LineSearchStage
from live_hessian_warp import LiveHessianStage
from mass_assembly_warp import MassAssemblyStage
from mass_product import MassProductStage
from microduck_euler_warp import replace_euler
from newton_gradient_warp import NewtonGradientStage
from newton_init_warp import NewtonInitStage
from newton_warp import CooperativeNewtonStage
from plane_capsule_warp import PlaneCapsuleStage
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state, start_state
from sensors_warp import SensorStage
from sparse_products_warp import ResidentProductsStage
from subtree_momentum_warp import SubtreeMomentumStage, OUTPUT_FIELDS as MOMENTUM_FIELDS


@wp.kernel(enable_backward=False)
def pack(
    mass: wp.array2d[float], rhs: wp.array2d[float],
    mass_offset: int, rhs_offset: int, target: wp.array2d[wp.float64],
):
    world, column = wp.tid()
    if column < mass.shape[1]:
        target[world, mass_offset + column] = wp.float64(mass[world, column])
    else:
        i = column - mass.shape[1]
        target[world, rhs_offset + i] = wp.float64(rhs[world, i])


@wp.kernel(enable_backward=False)
def unpack(
    source: wp.array2d[wp.float64], offset: int, output: wp.array2d[float],
):
    world, i = wp.tid()
    output[world, i] = wp.float32(source[world, offset + i])


def capture_replacement(model, data, solver, layout, substitutions, binned_apply=None):
    checks = ()
    if solver is not None:
        mass_offset = slot_range(layout, "mass", "P", 654).start
        rhs_offset = slot_range(layout, "rhs", "P", 61).start
        acceleration_offset = slot_range(layout, "acceleration", "P", 61).start
        checks = (wp.empty(data.nworld, dtype=wp.int32), wp.empty(data.nworld, dtype=wp.int32))
    replacements = []

    def replace(m, d, mass, factor, diagonal, output, rhs, store_factor=True):
        if m is not model or d is not data or store_factor or len(replacements) >= len(checks):
            raise RuntimeError("Unexpected inertia solve outside the dense Newton fixture")
        wp.launch(
            pack, dim=(d.nworld, mass.shape[1] + rhs.shape[1]),
            inputs=[mass, rhs, mass_offset, rhs_offset], outputs=[solver.p],
        )
        solver.run()
        wp.copy(checks[len(replacements)], solver.status)
        wp.launch(unpack, dim=output.shape, inputs=[solver.p, acceleration_offset], outputs=[output])
        replacements.append(mass is d.M)

    with ExitStack() as stack:
        if solver is not None:
            stack.enter_context(patch.object(smooth, "factor_solve_i", replace))
        branches = stack.enter_context(binned_apply.capture_branches()) if binned_apply is not None else ()
        capture = stack.enter_context(wp.ScopedCapture())
        for substitution in substitutions:
            stack.enter_context(substitution)
        mjw.step(model, data)
    if solver is not None and replacements != [True, False]:
        raise RuntimeError("Expected the smooth and damping-adjusted inertia solves")
    if binned_apply is not None:
        binned_apply.replace(capture.graph, branches)
    return capture.graph, checks


def profile_graph_pair(expected, actual):
    wp.synchronize()
    driver = CDLL("libcuda.so.1")
    if driver.cuProfilerStart() != 0:
        raise RuntimeError("CUDA profiler failed to start")
    try:
        for graph in (expected, actual):
            wp.capture_launch(graph)
            wp.synchronize()
    finally:
        if driver.cuProfilerStop() != 0:
            raise RuntimeError("CUDA profiler failed to stop")


def compare_rollouts(reference, candidate, expected, actual, checks, branch_stage, inputs,
                     extra_fields=(), compare_contacts=False, expect_badqacc=False, time_graphs=False,
                     profile_graph_step=None):
    scalars = 0
    constraint_values = 0
    contact_values = 0
    bad_qacc_world_steps = 0
    fields = (
        "qacc_smooth", "qacc", "qpos", "qvel", "qacc_warmstart", "time",
        "xipos", "xiquat", "xpos", "xquat", "xanchor", "xaxis",
    )
    fields += extra_fields
    warmup_steps = 4
    graphs = {"warp": expected, "rumoca": actual}
    timings = {
        name: [(wp.Event(enable_timing=True), wp.Event(enable_timing=True))
               for _ in range(STEPS - warmup_steps)]
        for name in graphs
    } if time_graphs else {}
    for step in range(1, STEPS + 1):
        if (step - 1) % 4 == 0:
            for field, samples in inputs.items():
                source = samples[(step - 1) // 4]
                wp.copy(getattr(reference, field), source)
                wp.copy(getattr(candidate, field), source)
        if step == profile_graph_step:
            profile_graph_pair(expected, actual)
        elif time_graphs and step > warmup_steps:
            order = graphs if step % 2 else reversed(graphs)
            for name in order:
                start, end = timings[name][step - warmup_steps - 1]
                wp.record_event(start)
                wp.capture_launch(graphs[name])
                wp.record_event(end)
        else:
            wp.capture_launch(expected)
            wp.capture_launch(actual)
        for status in checks:
            if (status.numpy() < 0).any():
                raise RuntimeError(f"Rumoca solver failed at step {step}")
        if branch_stage is not None and (branch_stage.clock.status.numpy() < 0).any():
            raise RuntimeError(f"Rumoca kinematics failed at step {step}")
        contact_count = reference.nacon.numpy()
        np.testing.assert_array_equal(contact_count, candidate.nacon.numpy())
        if compare_contacts:
            count = int(contact_count[0])
            for field in ("dist", "pos", "frame", "includemargin", "friction", "solref", "solreffriction", "solimp",
                          "dim", "geom", "efc_address", "worldid", "type", "geomcollisionid", "adhesion"):
                left = getattr(reference.contact, field).numpy()[:count]
                right = getattr(candidate.contact, field).numpy()[:count]
                np.testing.assert_array_equal(left.view(np.uint32), right.view(np.uint32),
                                              err_msg=f"sorted contact {field} at step {step}")
                contact_values += right.size
        stock_overflow = reference.overflow.numpy()
        np.testing.assert_array_equal(stock_overflow, candidate.overflow.numpy(), err_msg=f"overflow flags at step {step}")
        invalid = (stock_overflow & int(OverflowType.BADQACC)) != 0
        invalid_count = int(np.count_nonzero(invalid))
        bad_qacc_world_steps += invalid_count
        if invalid_count and not expect_badqacc:
            raise RuntimeError(f"Warp reported BADQACC at step {step}, worlds {np.flatnonzero(invalid).tolist()}")
        row_overflow = (stock_overflow & int(OverflowType.NEFC | OverflowType.NJMAX_NNZ)) != 0
        if np.any(row_overflow):
            raise RuntimeError(
                f"Warp skipped canonical constraint ordering at step {step} for worlds "
                f"{np.flatnonzero(row_overflow).tolist()} after row or sparse Jacobian overflow")
        np.testing.assert_array_equal(reference.solver_niter.numpy(), candidate.solver_niter.numpy())
        rows = reference.nefc.numpy()
        np.testing.assert_array_equal(rows, candidate.nefc.numpy())
        active = np.arange(reference.njmax)[None, :] < rows[:, None]
        for field in ("type", "id", "D", "aref", "force", "state"):
            left = getattr(reference.efc, field).numpy()[active]
            right = getattr(candidate.efc, field).numpy()[active]
            np.testing.assert_array_equal(left.view(np.uint32), right.view(np.uint32),
                                          err_msg=f"constraint {field} at step {step}")
            constraint_values += right.size
        for field in fields:
            left = getattr(reference, field).numpy()
            right = getattr(candidate, field).numpy()
            # Singleton buffers can be shared by the whole batch.
            values = right[~invalid] if invalid_count and right.shape[0] == invalid.size else right
            if not np.isfinite(values).all():
                raise RuntimeError(f"{field} is nonfinite at step {step} in a world without BADQACC")
            np.testing.assert_array_equal(left.view(np.uint32), right.view(np.uint32), err_msg=f"{field} at step {step}")
            scalars += right.size
    elapsed_ms = {
        name: [wp.get_event_elapsed_time(start, end) for start, end in events]
        for name, events in timings.items()
    }
    return scalars, constraint_values, contact_values, bad_qacc_world_steps, elapsed_ms


def prepare_frames(cubin, gpu_model, candidate):
    dispatch = json.loads(cubin.with_name("dispatch.json").read_text())
    entry, = [entry for entry in dispatch["maps"] if entry["stage"]["points"] == gpu_model.nbody]
    threads = entry["block_threads"]
    blocks = (candidate.nworld * gpu_model.nbody + threads - 1) // threads
    launch = dimensions(blocks, threads)
    arrays, captures = inertial_frames.map_buffers(entry, gpu_model, candidate, launch)
    name = f'{inertial_frames.FIXTURE}_map_{entry["family"]}_batch'
    return (Kernel(cubin, name), launch, arrays), captures


def replay(args, scene, description):
    xml, cubin, worlds = args.xml.resolve(), args.cubin, args.worlds
    report = None if args.deployment is None else json.loads(args.deployment.read_text())
    if report is not None and hashlib.sha256(xml.read_bytes()).hexdigest() != report["model_sha256"]:
        raise RuntimeError("XML does not match the captured Warp deployment")
    determinism = DeterminismType.ALL
    if report is not None and report["worlds"] == worlds:
        captured = report["fixture"].get("determinism")
        if captured is not None and captured != int(determinism):
            raise RuntimeError("Capture the deployment with --deterministic for a bitwise rollout at this batch size")
    model = load(xml)
    initial = self_contact_state(model) if args.self_contact and scene == "collision" else start_state(model, scene)
    gpu_model, reference = gpu_data(model, initial, worlds)
    _, candidate = gpu_data(model, initial, worlds)
    tile, = gpu_model.M_tiles
    if (tile.size, tile.adr.size, reference.M.shape[1]) != (61, 1, 654):
        raise RuntimeError("Expected one 61-DOF inertia factor per world")
    gpu_model.opt.deterministic = determinism
    layout, solver, cooperative_inertia = None, None, None
    if cubin is not None:
        layout = description["layout"]
        inputs = np.full((worlds, layout["p_scalars"]), np.nan, dtype=np.float64)
        row, column = packed_coordinates(tile.elemid.numpy().reshape(61, 61), 654)
        inputs[:, slot_range(layout, "row", "P", 654)] = row
        inputs[:, slot_range(layout, "column", "P", 654)] = column
        solver = ClockSolver(cubin, FIXTURE, inputs, description)
    inputs = {}
    intervals = (STEPS + 3) // 4
    if args.action_seed is not None:
        generator = np.random.default_rng(args.action_seed)
        inputs["ctrl"] = [
            wp.array(generator.uniform(-1, 1, reference.ctrl.shape).astype(np.float32))
            for _ in range(intervals)
        ]
    if args.wrench_seed is not None:
        generator = np.random.default_rng(args.wrench_seed)
        inputs["xfrc_applied"] = [sample_body_wrenches(reference, generator) for _ in range(intervals)]
    frame_stage = None
    resident_frames = None
    attachments = None
    body_forces = None
    subtree_momentum = None
    sensors = None
    external_wrenches = None
    branch_stage = None
    resident_branches = None
    center_of_mass = None
    mass_assembly = None
    mass_stage = None
    jac_stage = None
    resident_products = None
    actuation = None
    newton_stage = None
    cooperative_newton = None
    euler_stage = None
    broadphase = None
    convex_support = None
    plane_capsule = None
    contact_rows = None
    contact_jacobian = None
    contact_layout = None
    contact_order = None
    joint_rows = None
    connect_rows = None
    constraint_force = None
    live_hessian = None
    newton_gradient = None
    newton_init = None
    line_search = None
    binned_apply = None
    graph = None
    substitutions = []
    try:
        if args.inertia_warp_cubin is not None:
            cooperative_inertia = CooperativeInertiaStage(args.inertia_warp_cubin, report, worlds, tile.elemid)
            substitutions.append(cooperative_inertia.replace(gpu_model, candidate))
        if args.inertial_cubin is not None:
            frame_stage, _captures = prepare_frames(args.inertial_cubin, gpu_model, candidate)
            substitutions.append(inertial_frames.replace_inertial_frames(candidate, *frame_stage))
        if args.resident_inertial_cubin is not None:
            resident_frames = ResidentInertialFrames(gpu_model, candidate, args.resident_inertial_cubin, report)
            substitutions.append(resident_frames.replace())
        if args.inertial_parity_preamble is not None:
            substitutions.append(replace_inertial_parity(args.inertial_parity_preamble))
        if args.attachment_frames is not None:
            attachments = AttachmentStage(gpu_model, candidate, args.attachment_frames)
            substitutions.append(attachments.replace())
        if args.attachment_parity_preamble is not None:
            substitutions.append(replace_attachment_parity(args.attachment_parity_preamble))
        if args.branches_cubin is not None:
            branch_stage = BranchSolver(model, gpu_model, candidate, args.branches_cubin, threads=256)
            substitutions.append(branch_stage.replace(candidate))
        if args.resident_branches_cubin is not None:
            resident_branches = ResidentBranchStage(model, gpu_model, candidate, args.resident_branches_cubin, report)
            substitutions.append(resident_branches.replace())
        if args.center_of_mass_cubin is not None:
            center_of_mass = CenterOfMassStage(gpu_model, candidate, args.center_of_mass_cubin, report)
            substitutions.append(center_of_mass.replace())
        if args.mass_assembly_cubin is not None:
            mass_assembly = MassAssemblyStage(gpu_model, candidate, args.mass_assembly_cubin, report)
            substitutions.append(mass_assembly.replace())
        if args.mass_cubin is not None:
            mass_stage = MassProductStage(gpu_model, candidate, args.mass_cubin, threads=256)
            substitutions.append(mass_stage.replace(gpu_model, candidate))
        if args.jacobian_cubin is not None:
            jac_stage = JacobianStage(candidate, args.jacobian_cubin, threads=256)
            substitutions.append(jac_stage.replace(gpu_model, candidate))
        if args.resident_products_cubin is not None:
            resident_products = ResidentProductsStage(gpu_model, candidate, args.resident_products_cubin, report)
            substitutions.append(resident_products.replace())
        if args.actuation is not None:
            actuation = ActuationStage(gpu_model, candidate, args.actuation)
            substitutions.append(actuation.replace())
        if args.body_forces is not None:
            body_forces = BodyForceStage(gpu_model, candidate, args.body_forces)
            substitutions.append(body_forces.replace())
        if args.subtree_momentum is not None:
            subtree_momentum = SubtreeMomentumStage(gpu_model, candidate, args.subtree_momentum)
            substitutions.append(subtree_momentum.replace())
        if args.sensors is not None:
            sensors = SensorStage(gpu_model, candidate, args.sensors)
            substitutions.append(sensors.replace())
        if args.external_wrenches is not None:
            external_wrenches = ExternalWrenchStage(gpu_model, candidate, args.external_wrenches)
            substitutions.append(external_wrenches.replace())
        if args.blocked_newton_cubin is not None:
            newton_stage = BlockedNewtonStage(gpu_model, candidate, args.blocked_newton_cubin)
            substitutions.append(newton_stage.replace(gpu_model, candidate))
        if args.newton_warp_cubin is not None:
            cooperative_newton = CooperativeNewtonStage(
                gpu_model, candidate, args.newton_warp_cubin, args.deployment,
            )
            substitutions.append(cooperative_newton.replace(gpu_model, candidate))
        if args.euler_warp_cubin is not None:
            euler_stage = EulerStage(gpu_model, candidate, args.euler_warp_cubin, report)
            substitutions.append(euler_stage.replace(candidate))
        if args.euler_parity_preamble is not None:
            substitutions.append(replace_euler(args.euler_parity_preamble, 1))
        if args.joint_rows is not None:
            joint_rows = JointRowStage(gpu_model, candidate, args.joint_rows, report)
            substitutions.append(joint_rows.replace())
        if args.connect_rows is not None:
            connect_rows = ConnectRowStage(gpu_model, candidate, args.connect_rows, report)
            substitutions.append(connect_rows.replace())
        if args.constraint_force is not None:
            constraint_force = ConstraintForceStage(gpu_model, candidate, args.constraint_force, report)
            substitutions.append(constraint_force.replace())
        if args.live_hessian is not None:
            live_hessian = LiveHessianStage(gpu_model, candidate, args.live_hessian, report)
            substitutions.append(live_hessian.replace())
        if args.newton_gradient is not None:
            newton_gradient = NewtonGradientStage(gpu_model, candidate, args.newton_gradient, report)
            substitutions.append(newton_gradient.replace())
        if args.newton_init is not None:
            newton_init = NewtonInitStage(gpu_model, candidate, args.newton_init, report)
            substitutions.append(newton_init.replace())
        if args.line_search is not None:
            line_search = LineSearchStage(gpu_model, candidate, args.line_search, report)
            substitutions.append(line_search.replace())
        if scene == "collision" and args.broadphase_cubin is not None:
            broadphase = BroadphaseStage(gpu_model, candidate, args.broadphase_cubin, report)
            substitutions.append(broadphase.replace())
        if scene == "collision" and args.convex_support_cubins is not None:
            convex_support = ConvexSupportStage(candidate, report, args.convex_support_cubins.resolve())
            substitutions.append(convex_support.replace())
        if scene == "collision" and args.plane_capsule is not None:
            plane_capsule = PlaneCapsuleStage(gpu_model, candidate, args.plane_capsule, report)
            substitutions.append(plane_capsule.replace())
        if scene == "collision" and args.contact_column is not None:
            contact_jacobian = ContactJacobianStage(gpu_model, candidate, args.contact_column, report)
            substitutions.append(contact_jacobian.replace())
        if scene == "collision" and args.contact_layout is not None:
            contact_layout = ContactLayoutStage(gpu_model, candidate, args.contact_layout, report)
            substitutions.append(contact_layout.replace())
        if args.contact_order is not None:
            contact_order = ContactOrderStage(gpu_model, candidate, args.contact_order, report, args.constraint_primary)
            substitutions.append(contact_order.replace())
        if scene == "collision" and args.contact_row_cubin is not None:
            contact_rows = ContactRowStage(gpu_model, candidate, args.contact_row_cubin, report)
            substitutions.append(contact_rows.replace())
        with wp.ScopedCapture() as capture:
            mjw.step(gpu_model, reference)
        if args.binned_apply_cubin is not None:
            binned_apply = open_scatter_stage(args)
        graph, checks = capture_replacement(gpu_model, candidate, solver, layout, substitutions, binned_apply)
        if args.graph_directory is not None:
            write_graph_dot(capture.graph, args.graph_directory / f"{scene}-warp.dot")
            write_graph_dot(graph, args.graph_directory / f"{scene}-rumoca.dot")
        if newton_stage is not None:
            checks += (newton_stage.clock.status,)
        if cooperative_inertia is not None:
            checks += (cooperative_inertia.status,)
        if cooperative_newton is not None:
            checks += (cooperative_newton.status,)
        if euler_stage is not None:
            checks += (euler_stage.status,)
        if contact_rows is not None:
            checks += (contact_rows.status,)
        extra_fields = ()
        if attachments is not None or args.attachment_parity_preamble is not None:
            extra_fields += ATTACHMENT_FIELDS
        if body_forces is not None:
            extra_fields += BODY_FORCE_FIELDS
        if subtree_momentum is not None:
            extra_fields += MOMENTUM_FIELDS
        elif sensors is not None:
            extra_fields += ("sensordata",)
        if external_wrenches is not None:
            extra_fields += EXTERNAL_WRENCH_FIELDS
        if actuation is not None:
            extra_fields += ACTUATION_FIELDS
        if center_of_mass is not None:
            extra_fields += ("subtree_com", "cinert", "cdof")
        if mass_assembly is not None:
            extra_fields += ("crb", "M")
        if broadphase is not None:
            extra_fields += ("ncollision",)
        scalars, constraint_values, contact_values, bad_qacc_world_steps, elapsed_ms = compare_rollouts(
            reference, candidate, capture.graph, graph, checks, branch_stage, inputs,
            extra_fields, compare_contacts=any((plane_capsule, convex_support, contact_order)),
            expect_badqacc=args.expect_badqacc,
            time_graphs=args.time_graphs,
            profile_graph_step=args.profile_graph_step,
        )
        training = None
        if args.training_signals is not None:
            from training_rollout import train_pair

            training_start = start_state(model, scene) if args.self_contact and scene == "collision" else initial
            training_start.qvel[:] = 0
            training = train_pair(args, model, training_start, gpu_model, reference, candidate, capture.graph, graph)
    finally:
        del graph
        if binned_apply is not None:
            binned_apply.close()
        if solver is not None:
            solver.close()
        if cooperative_inertia is not None:
            cooperative_inertia.close()
        if frame_stage is not None:
            frame_stage[0].close()
        if resident_frames is not None:
            resident_frames.close()
        if branch_stage is not None:
            branch_stage.clock.close()
        if resident_branches is not None:
            resident_branches.close()
        if center_of_mass is not None:
            center_of_mass.close()
        if mass_assembly is not None:
            mass_assembly.close()
        if mass_stage is not None:
            mass_stage.clock.close()
        if jac_stage is not None:
            jac_stage.clock.close()
        if resident_products is not None:
            resident_products.close()
        if newton_stage is not None:
            newton_stage.clock.close()
        if cooperative_newton is not None:
            cooperative_newton.close()
        if euler_stage is not None:
            euler_stage.close()
        if broadphase is not None:
            broadphase.close()
        if convex_support is not None:
            convex_support.close()
        if contact_rows is not None:
            contact_rows.close()
    return {
        "scene": scene, "worlds": worlds, "steps": STEPS, "bit_exact_scalars": scalars,
        "bit_exact_constraint_fields": constraint_values,
        "bit_exact_sorted_contact_fields": contact_values,
        "bad_qacc_world_steps": bad_qacc_world_steps,
        **({"graph_step_ms": elapsed_ms} if elapsed_ms else {}),
        **({"training": training} if training is not None else {}),
        "inertial_frames_replaced": (frame_stage is not None or resident_frames is not None
                                     or args.inertial_parity_preamble is not None),
        "resident_inertial_frames": resident_frames is not None,
        "inertial_reference_launch": args.inertial_parity_preamble is not None,
        "attachment_frames_replaced": attachments is not None or args.attachment_parity_preamble is not None,
        "attachment_reference_launches": args.attachment_parity_preamble is not None,
        "body_forces_replaced": body_forces is not None,
        "subtree_momentum_replaced": subtree_momentum is not None,
        "sensors_replaced": sensors is not None,
        "external_wrenches_replaced": external_wrenches is not None,
        "kinematic_branches_replaced": branch_stage is not None or resident_branches is not None,
        "resident_kinematic_branches": resident_branches is not None,
        "center_of_mass_replaced": center_of_mass is not None,
        "mass_assembly_replaced": mass_assembly is not None,
        "mass_product_replaced": mass_stage is not None or resident_products is not None,
        "jacobian_product_replaced": jac_stage is not None or resident_products is not None,
        "resident_sparse_products": resident_products is not None,
        "actuation_replaced": actuation is not None,
        "blocked_newton_solve_replaced": args.blocked_newton_cubin is not None,
        "cooperative_newton_solve_replaced": args.newton_warp_cubin is not None,
        "cooperative_inertia_solves_replaced": args.inertia_warp_cubin is not None,
        "euler_kinematics_replaced": args.euler_warp_cubin is not None or args.euler_parity_preamble is not None,
        "euler_reference_launches": args.euler_parity_preamble is not None,
        "broadphase_replaced": broadphase is not None,
        "convex_support_replaced": convex_support is not None,
        "plane_capsule_replaced": plane_capsule is not None,
        "contact_jacobian_replaced": contact_jacobian is not None,
        "contact_layout_replaced": contact_layout is not None,
        "contact_order_replaced": contact_order is not None,
        "constraint_primary_replaced": args.constraint_primary is not None,
        "contact_rows_replaced": contact_rows is not None,
        "joint_rows_replaced": joint_rows is not None,
        "connect_rows_replaced": connect_rows is not None,
        "constraint_force_replaced": constraint_force is not None,
        "live_hessian_replaced": live_hessian is not None,
        "newton_gradient_replaced": newton_gradient is not None,
        "newton_init_replaced": newton_init is not None,
        "line_search_replaced": line_search is not None,
        "binned_apply_nodes_replaced": binned_apply.replacements if binned_apply is not None else 0,
        "binned_reduce_nodes_replaced": binned_apply.reduction_replacements if binned_apply is not None else 0,
        "binned_record_index_nodes_replaced": binned_apply.record_index_replacements if binned_apply is not None else 0,
        "binned_counter_prefix_nodes_replaced": binned_apply.counter_prefix_replacements if binned_apply is not None else 0,
        "binned_counter_nodes_replaced": binned_apply.counter_replacements if binned_apply is not None else {},
        **(binned_apply.graph_counts() if args.native_scatter else {}),
        "action_seed": args.action_seed,
        "wrench_seed": args.wrench_seed,
        "self_contact": args.self_contact and scene == "collision",
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("cubin", type=Path, nargs="?", help="Scalar inertia arithmetic cubin")
    parser.add_argument("--inertia-warp-cubin", type=Path)
    frames = parser.add_mutually_exclusive_group()
    frames.add_argument("--inertial-cubin", type=Path)
    frames.add_argument("--resident-inertial-cubin", type=Path)
    frames.add_argument("--inertial-parity-preamble", type=Path,
                        help="Use the Modelica inertial-frame operators in the Warp-compatible launch")
    attach = parser.add_mutually_exclusive_group()
    attach.add_argument("--attachment-frames", type=Path, help="Generated attachment-frame CUDA preamble")
    attach.add_argument("--attachment-parity-preamble", type=Path,
                        help="Use Modelica rigid-frame operators in Warp-compatible geom, site, and light launches")
    parser.add_argument("--body-forces", type=Path, help="Generated body-force CUDA preamble")
    parser.add_argument("--subtree-momentum", type=Path, help="Generated subtree momentum CUDA preamble")
    parser.add_argument("--sensors", type=Path, help="Generated sensor CUDA preamble")
    parser.add_argument("--external-wrenches", type=Path, help="Generated external wrench CUDA preamble")
    branches = parser.add_mutually_exclusive_group()
    branches.add_argument("--branches-cubin", type=Path)
    branches.add_argument("--resident-branches-cubin", type=Path)
    parser.add_argument("--center-of-mass-cubin", type=Path)
    parser.add_argument("--mass-assembly-cubin", type=Path)
    parser.add_argument("--mass-cubin", type=Path)
    parser.add_argument("--jacobian-cubin", type=Path)
    parser.add_argument("--resident-products-cubin", type=Path)
    parser.add_argument("--actuation", type=Path, help="Generated actuation CUDA preamble")
    newton = parser.add_mutually_exclusive_group()
    newton.add_argument("--blocked-newton-cubin", type=Path)
    newton.add_argument("--newton-warp-cubin", type=Path)
    euler = parser.add_mutually_exclusive_group()
    euler.add_argument("--euler-warp-cubin", type=Path)
    euler.add_argument("--euler-parity-preamble", type=Path,
                       help="Use the Modelica Euler operators in Warp-compatible launches")
    parser.add_argument("--broadphase-cubin", type=Path)
    parser.add_argument("--convex-support-cubins", type=Path)
    parser.add_argument("--plane-capsule", type=Path)
    parser.add_argument("--contact-column", type=Path)
    parser.add_argument("--contact-layout", type=Path)
    parser.add_argument("--contact-order", type=Path)
    parser.add_argument("--constraint-primary", type=Path, help="Generated primary constraint key arithmetic")
    parser.add_argument("--contact-row-cubin", type=Path)
    parser.add_argument("--joint-rows", type=Path)
    parser.add_argument("--connect-rows", type=Path)
    parser.add_argument("--constraint-force", type=Path)
    parser.add_argument("--live-hessian", type=Path)
    parser.add_argument("--newton-gradient", type=Path)
    parser.add_argument("--newton-init", type=Path)
    parser.add_argument("--line-search", type=Path)
    add_scatter_arguments(parser)
    parser.add_argument("--deployment", "--newton-deployment", type=Path, help="Warp cooperative launch report")
    parser.add_argument("--action-seed", type=int, help="Apply seeded motor controls every four physics steps")
    parser.add_argument("--wrench-seed", type=int, help="Apply seeded external body wrenches every four physics steps")
    parser.add_argument("--expect-badqacc", action="store_true",
                        help="Require a stock BADQACC and compare flagged worlds' raw output bits")
    parser.add_argument("--scene", choices=("free", "collision"), help="Replay a single scene (default: both)")
    parser.add_argument("--self-contact", action="store_true", help="Start the collision scene at the upper body contact pose")
    parser.add_argument("--worlds", type=int, default=16)
    parser.add_argument("--graph-directory", type=Path, help="Write both CUDA graphs for each scene to a new directory")
    parser.add_argument("--training-signals", type=Path, help="Run paired PPO training using the generated policy signals cubin")
    parser.add_argument("--training-policy", type=Path,
                        help="Exact learner settings from a pinned MJLab comparison report")
    parser.add_argument("--training-updates", type=int, default=2)
    parser.add_argument("--training-rollout-steps", type=int, default=8)
    parser.add_argument("--training-seed", type=int, default=42)
    parser.add_argument("--training-pairs", type=int, default=2)
    parser.add_argument("--time-graphs", action="store_true",
                        help="Report CUDA event times for both physics graphs after four warmup steps")
    parser.add_argument("--profile-graph-step", type=int,
                        help="Bracket the Warp and Rumoca launches of one step with the CUDA profiler API")
    args = parser.parse_args()
    validate_scatter_arguments(parser, args)
    if args.worlds < 1:
        parser.error("--worlds must be positive")
    args.training_config = None
    if args.training_policy is not None:
        if args.training_signals is None:
            parser.error("--training-policy requires --training-signals")
        args.training_config = json.loads(args.training_policy.read_text())
        if args.training_config["num_steps_per_env"] != args.training_rollout_steps:
            parser.error("The learner configuration and paired rollout length must agree")
    minibatches = 4 if args.training_config is None else args.training_config["algorithm"]["num_mini_batches"]
    if args.training_signals is not None and (
        args.training_updates < 1 or args.training_pairs < 1 or args.training_rollout_steps < 2
        or minibatches < 1 or args.training_rollout_steps * args.worlds % minibatches
    ):
        parser.error("Training requires positive pairs and updates, at least two rollout steps, and equal minibatches")
    if args.profile_graph_step is not None:
        if not 1 <= args.profile_graph_step <= STEPS or args.scene is None:
            parser.error("--profile-graph-step requires one scene and a step in the rollout")
        if args.time_graphs:
            parser.error("Run profiler traces separately from CUDA event timing")
    if (args.cubin is None) == (args.inertia_warp_cubin is None):
        parser.error("Select either the scalar inertia cubin or --inertia-warp-cubin")
    if args.resident_products_cubin is not None and (args.mass_cubin is not None or args.jacobian_cubin is not None):
        parser.error("--resident-products-cubin already replaces the two sparse products")
    if args.constraint_primary is not None and args.contact_order is None:
        parser.error("--constraint-primary requires --contact-order")
    if any((args.newton_warp_cubin, args.inertia_warp_cubin, args.euler_warp_cubin, args.euler_parity_preamble,
            args.resident_inertial_cubin, args.inertial_parity_preamble, args.resident_branches_cubin,
            args.center_of_mass_cubin, args.mass_assembly_cubin, args.broadphase_cubin,
            args.resident_products_cubin, args.actuation, args.attachment_frames, args.attachment_parity_preamble,
            args.body_forces,
            args.subtree_momentum, args.sensors, args.external_wrenches, args.convex_support_cubins, args.plane_capsule,
            args.contact_column, args.contact_layout, args.contact_order, args.contact_row_cubin, args.joint_rows,
            args.connect_rows, args.constraint_force, args.live_hessian, args.newton_gradient, args.newton_init,
            args.line_search)) and args.deployment is None:
        parser.error("The Warp launch substitutions require --deployment")
    check_gpu_versions()
    if args.graph_directory is not None:
        args.graph_directory.mkdir(parents=True)
    description = None if args.cubin is None else json.loads(args.cubin.with_name("layout.json").read_text())
    with wp.ScopedDevice("cuda:0"):
        bad_qacc_world_steps = 0
        scenes = (args.scene,) if args.scene is not None else ("free", "collision")
        for scene in scenes:
            result = replay(args, scene, description)
            bad_qacc_world_steps += result["bad_qacc_world_steps"]
            print(json.dumps(result), flush=True)
        if args.expect_badqacc and not bad_qacc_world_steps:
            raise RuntimeError("Expected the stock rollout to report BADQACC")


if __name__ == "__main__":
    main()
