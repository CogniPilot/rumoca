# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Export stock Mjlab inputs and expected outputs for an independent Rust/CUDA check."""

import argparse
from hashlib import file_digest
from pathlib import Path
from time import perf_counter
from unittest.mock import patch

import numpy as np
import torch
import warp as wp


def timed_walking_environment(args):
    """Time the reference model separately from loading the saved policy."""
    from mjlab.scene import Scene
    from verify_walking_step import walking_environment
    from mjlab.sim.sim import Simulation

    compile_scene, init = Scene.compile, Simulation.__init__

    def compile_model(scene):
        start = perf_counter()
        model = compile_scene(scene)
        print(f"MicroDuck scene compile {perf_counter() - start:.6f} s", flush=True)
        return model

    def init_sim(sim, *params, **kwargs):
        start = perf_counter()
        init(sim, *params, **kwargs)
        wp.synchronize_device(sim.wp_device)
        print(f"MicroDuck {args.worlds} worlds, GPU physics setup including graphs "
              f"{perf_counter() - start:.6f} s", flush=True)

    with patch.object(Scene, "compile", compile_model), patch.object(Simulation, "__init__", init_sim):
        return walking_environment(args)

STATIC = (
    "qpos0", "body_parentid", "body_mocapid", "body_jntnum", "body_jntadr", "body_pos",
    "body_quat", "jnt_type", "jnt_qposadr", "jnt_pos", "jnt_axis", "body_branches",
    "body_branch_start", "geom_bodyid", "geom_quat", "geom_pos", "geom_priority",
    "geom_condim", "geom_solref", "geom_solimp", "geom_margin", "geom_gap", "geom_adhesion",
    "geom_type", "geom_dataid", "mesh_vertadr", "mesh_graphadr", "mesh_graph", "mesh_vert",
    "mesh_polyadr", "mesh_polymapadr", "mesh_polymapnum", "mesh_polymap", "mesh_polynormal",
    "mesh_polyvertadr", "mesh_polyvertnum", "mesh_polyvert", "nxn_geom_pair_filtered",
    "nxn_pairid_filtered",
    "dof_solref", "dof_solimp", "jnt_solref", "jnt_solimp", "jnt_range", "jnt_margin",
    "actuator_ctrlrange", "actuator_forcerange", "actuator_trnid",
)
RANDOMIZED = ("geom_friction", "body_ipos", "body_iquat", "body_mass", "body_subtreemass",
              "body_inertia", "body_invweight0", "dof_armature", "dof_damping", "dof_frictionloss",
              "dof_invweight0")
STATE = ("qpos", "qvel", "qacc_warmstart")
FRAMES = ("xpos", "xquat", "xanchor", "xaxis", "geom_xpos", "geom_xquat", "xipos", "xiquat",
          "subtree_com", "cinert", "cdof", "M", "qfrc_actuator", "qfrc_bias", "qfrc_smooth",
          "qacc_smooth", "nefc", "nf", "nl", "solver_niter", "qacc", "qfrc_constraint")
CONTACT = ("geom", "geomcollisionid", "worldid", "dist", "pos", "frame", "type", "dim",
           "friction", "includemargin", "solref", "solimp")


def servo_parameters(actuator):
    """Extract the model's motor table in BAM m6 parameter order."""
    bam = actuator._bam_model
    if not (bam.stribeck and bam.load_dependent and bam.directional and bam.quadratic
            and actuator._joint_models is not None and actuator._dof_ids.tolist() == list(range(6, 21))):
        raise ValueError("expected the per-joint MicroDuck BAM m6 profile")
    names = (
        "kt", "R", "current_limit", "friction_base", "friction_stribeck", "dtheta_stribeck",
        "alpha", "friction_viscous", "load_friction_external", "load_friction_motor",
        "load_friction_external_stribeck", "load_friction_motor_stribeck",
        "load_friction_external_quad", "load_friction_motor_quad",
    )
    parameters = [bam.get_parameters()[name].value.cpu().numpy() for name in names]
    parameters[3:3] = [np.full(15, bam.actuator.error_gain), np.full(15, bam.actuator.max_pwm)]
    return np.column_stack(parameters).astype("<f4")


def servo_state(actuator):
    """Record the supply and the most recent external and motor loads."""
    data = actuator._data
    as_tensor = actuator._as_tensor
    voltage = actuator.vin_tensor
    supply = torch.cat((voltage, torch.full_like(voltage, actuator.cfg.vin_min),
                        actuator.vin_drop_gain, torch.full_like(voltage, actuator._base_kp),
                        actuator.kp_scale, actuator.kd_scale, actuator.friction_scale), dim=1)
    previous = actuator._prev_motor_torque
    applied = as_tensor(data.qfrc_actuator)
    load = (-as_tensor(data.qfrc_bias) + as_tensor(data.qfrc_constraint)
            - actuator._dof_friction_force(applied.shape[-1]))
    history = torch.cat((previous, applied[:, 6:], load[:, 6:]), dim=1)
    return supply.cpu().numpy(), history.cpu().numpy()


def servo_capture(actuator, servo):
    """Record the delayed targets, supply and gearbox loads at the BAM boundary."""
    compute = actuator.compute
    data = actuator._data
    as_tensor = actuator._as_tensor

    def record(command):
        # A reset calls the actuator for the whole batch before forward().
        # Only the final call preceding each step drives an integration.
        servo["bam_supply"], servo["bam_history"] = servo_state(actuator)
        servo["bam_target"] = command.position_target.cpu().numpy()
        if not torch.equal(command.pos, as_tensor(data.qpos)[:, 7:]) or not torch.equal(
            command.vel, as_tensor(data.qvel)[:, 6:]
        ):
            raise ValueError("unexpected servo state source")
        servo["bam_load"] = actuator._prev_motor_torque.abs().sum(dim=-1).cpu().numpy()
        return compute(command)

    return patch.object(actuator, "compute", record)


def ground_reset(env, data, worlds):
    """The flat reset begins in the air. Settle before freezing the paired starting state."""
    zero = torch.zeros((worlds, env.unwrapped.action_manager.total_action_dim), device="cuda:0")
    for decision in range(1, 9):
        _, _, done, _ = env.step(zero)
        count = int(data.nacon.numpy()[0])
        ids = data.contact.worldid.numpy()[:count]
        if not done.any() and np.all(np.bincount(ids, minlength=worlds) > 0):
            if not np.all(data.contact.geom.numpy()[:count, 0] == 0):
                raise ValueError("unexpected mesh contact on reset")
            print(f"Grounded all {worlds} worlds after {4 * decision} settling ticks")
            return
    raise ValueError("could not ground the walking reset")


def restore_grounded_state(folder, data, worlds):
    """Restore only the starting state. All 24 steps and the update run again."""
    def read(key, width):
        raw = np.fromfile(folder / f"{key}.bin", "<f4")
        if raw.size != worlds * width or not np.isfinite(raw).all():
            raise ValueError(f"invalid grounded state for {key}")
        return raw.reshape(worlds, width)

    for key, width in zip(STATE, (22, 21, 21), strict=True):
        dst = getattr(data, key)
        src = read(key, width)
        if dst.shape != src.shape or dst.dtype != wp.float32:
            raise ValueError(f"unexpected {key} layout")
        wp.copy(dst, wp.array(src, device=dst.device))
    wp.synchronize()
    return read("bam_history_start", 45)


def report_hosted_capture(args, sim, widths):
    """Emit exact raw observations after both timing loops have finished."""
    root = args.output
    ticks = 4 * args.steps
    submissions, = np.fromfile(root / "warp_submissions.bin", "<u4")
    expected = 2 * ticks + 2 * args.steps if args.reuse_physics_graphs else ticks + 1
    if submissions != expected:
        raise ValueError(f"expected {expected} graph submissions, captured {submissions}")
    from verify_walking_step import GPU_PACKAGES

    versions = "\t".join(f"{key}={value}" for key, value in GPU_PACKAGES.items())
    print(f"microduck_capture_v1\tseed={args.seed}\tworlds={args.worlds}\t{versions}"
          f"\tgpu={sim.wp_device.name}\tsm={sim.wp_device.arch}\tpower=unmeasured"
          f"\tpolicy=linear_gaussian\tfeatures=32\tmotors=15\theads=29\tupdates=1"
          f"\treset=grounded_each_sample\tforward_refreshes={args.steps - 1}"
          f"\tgradient_threads_all={widths['ALL']}\tgradient_threads_none={widths.get('NONE', widths['ALL'])}"
          f"\treuse_warp_physics_graphs={int(args.reuse_physics_graphs)}")
    for path in (args.checkpoint, args.servo_cubin, args.policy_build / "microduck_policy.cubin",
                 args.policy_build / "policy_actor.cubin", args.policy_build / "update/policy_update.cubin",
                 root / "policy_weights.bin", root / "policy_noise.bin", root / "qpos.bin",
                 root / "qvel.bin", root / "qacc_warmstart.bin", root / "bam_history_start.bin"):
        with path.open("rb") as stream:
            print(f"microduck_input_v1\tname={path.name}\tsha256={file_digest(stream, 'sha256').hexdigest()}")

    # Counts describe the separate, untimed deterministic trace. NONE may
    # follow another trajectory, even though it starts from the same reset.
    counts = []
    for name, length in (("nacon", ticks), ("nefc", ticks * args.worlds), ("solver_niter", ticks * args.worlds)):
        values = np.fromfile(root / f"{name}.bin", "<i4")
        if values.size != length or np.any(values < 0):
            raise ValueError(f"invalid deterministic {name} count")
        counts.append(f"{name}_sum={values.sum(dtype=np.int64)}")
    print("microduck_trace_v1\tmode=ALL\t" + "\t".join(counts))

    modes = [("ALL", "warp_ns.bin", "bitwise_replay")]
    if args.default_warp_control:
        modes.append(("NONE", "warp_default_ns.bin", "finite_uninterrupted"))
    for mode, filename, check in modes:
        width = widths[mode]
        raw = (root / filename).read_bytes()
        if len(raw) != 8 * args.timing_samples:
            raise ValueError(f"unexpected timing length for {mode}")
        times = np.frombuffer(raw, "<u8")
        if not times.all():
            raise ValueError(f"zero duration for {mode}")
        for sample, ns in enumerate(times, start=1):
            print(f"microduck_sample_v1\tengine=mujoco_warp\tmode={mode}\tworlds={args.worlds}"
                  f"\tdecisions={args.steps}\tticks_per_decision=4\tppo_epochs={args.ppo_epochs}"
                  f"\tsample={sample}\telapsed_ns={ns}\tscope=submit_to_sync"
                  f"\tsubmissions={submissions}\tcheck={check}\tgradient_threads={width}")


def record_constraint_rows(data, append, capacity=64):
    """Keep the dense trace layout, clearing only unused capacity on the host."""
    counts = data.nefc.numpy()
    if np.any((counts < 0) | (counts > capacity)):
        raise ValueError("invalid walking constraint count")
    padding = np.arange(capacity) >= counts[:, None]
    for name in ("J", "D", "vel", "aref", "frictionloss", "force"):
        # Warp may leave values from settling beyond nefc. Only the first
        # nefc rows participate in a solve. Never write back into the solver.
        rows = getattr(data.efc, name)[:, :capacity].contiguous().numpy().copy()
        rows[padding] = 0
        append(f"efc_{name}", rows)


def capture(args, env, policy):
    from verify_walking_step import DeterminismType

    sim = env.unwrapped.sim
    model, data = sim.wp_model, sim.wp_data
    sim.wp_model.opt.deterministic = DeterminismType.ALL
    if args.policy_build:
        from warp_walking_policy import ITERATION_LIMITS, compare
        if not sim.use_cuda_graph:
            raise RuntimeError("the hosted comparison requires CUDA graphs")
        # Both sides use the same fixed iteration caps. Keep their status
        # bits and avoid device printf in the timed stock reference.
        model.opt.warn_overflow &= ~ITERATION_LIMITS
    sim.create_graph()
    step = sim.step
    if args.policy_build:
        if {p.name for p in args.output.iterdir()} != {"policy_weights.bin", "policy_noise.bin"}:
            raise ValueError("expected a fresh reference directory with just policy weights and noise")
    else:
        args.output.mkdir()
    observation, _ = env.unwrapped.reset(seed=args.seed)
    if args.policy_build:
        ground_reset(env, data, args.worlds)
    for name in ("timestep", "impratio_invsqrt", "tolerance", "ls_tolerance", "gravity"):
        getattr(model.opt, name).numpy().tofile(args.output / f"{name}.bin")
    for name in STATIC:
        values = getattr(model, name).numpy()
        print(name, values.shape)
        values.tofile(args.output / f"{name}.bin")

    def append(name, values):
        with (args.output / f"{name}.bin").open("ab") as stream:
            # The applied force planes can contain hundreds of MiB of zeros.
            # Only skip bitwise zeros so signed zeros survive exact replay.
            if values.nbytes >= 4096 and values.flags.c_contiguous and not values.view(np.uint8).any():
                stream.truncate(stream.tell() + values.nbytes)
            else:
                values.tofile(stream)

    reset = np.ones(args.worlds, dtype=bool)
    servo = {}

    def record():
        append("reset", reset.astype("<i4"))
        if np.any(reset):
            append("bam_history_start", servo["bam_history"])
        for key, value in servo.items():
            append(key, value)
        servo.clear()
        for name in STATE:
            append(name, getattr(data, name).numpy()[reset])
        reset.fill(False)
        for name in ("ctrl", "qfrc_applied", "xfrc_applied"):
            append(name, getattr(data, name).numpy())
        for name in RANDOMIZED:
            append(name, getattr(model, name).numpy())
        step()
        count = int(data.nacon.numpy()[0])
        if not 0 <= count <= data.naconmax:
            raise ValueError("contact buffer overflow")
        append("nacon", np.array([count], dtype="<i4"))
        for name in FRAMES:
            append(name, getattr(data, name).numpy())
        for name in STATE:
            append(f"next_{name}", getattr(data, name).numpy())
        record_constraint_rows(data, append)
        for name in CONTACT:
            append(f"contact_{name}", getattr(data.contact, name).numpy()[:count])

    (actuator,) = env.unwrapped.scene["robot"].actuators
    motors = servo_parameters(actuator)
    append("bam_motor", motors)
    if args.policy_build:
        supply, history = servo_state(actuator)
        if args.grounded_state is not None:
            history = restore_grounded_state(args.grounded_state, data, args.worlds)
            print("Restored grounded qpos, qvel, warm acceleration and BAM history before timing")
        widths = compare(args, sim, motors, supply, history, servo, record)
        report_hosted_capture(args, sim, widths)
        return
    with patch.object(sim, "step", record), servo_capture(actuator, servo):
        for _ in range(args.steps):
            observation, _, done, _ = env.step(policy(observation))
            reset[:] = done.cpu().numpy().reshape(-1) != 0


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("checkpoint", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--seed", default=17, type=int)
    parser.add_argument("--worlds", default=8, type=int)
    parser.add_argument("--steps", default=64, type=int)
    parser.add_argument("--policy-build", type=Path)
    parser.add_argument("--servo-cubin", type=Path)
    parser.add_argument("--ppo-epochs", type=int)
    parser.add_argument("--gradient-threads", type=int, nargs=2, default=(128, 128), metavar=("ALL", "NONE"))
    parser.add_argument("--timing-samples", type=int)
    parser.add_argument("--default-warp-control", action="store_true")
    parser.add_argument("--record-live", type=Path)
    parser.add_argument("--grounded-state", type=Path,
                        help="Restore a previous grounded reset for a second acquisition order.")
    parser.add_argument("--reuse-physics-graphs", action="store_true",
                        help="Reuse Mjlab's deterministic step and forward graphs across decisions.")
    args = parser.parse_args()
    if args.record_live and not args.default_warp_control:
        parser.error("--record-live requires --default-warp-control")
    if args.policy_build and (not 1 <= args.worlds <= 8192 or args.steps != 6 or not args.servo_cubin
                              or (args.ppo_epochs or 0) < 1 or (args.timing_samples or 0) < 1):
        parser.error("the hosted comparison requires 1–8192 worlds, 6 decisions, a servo cubin, epochs and samples")
    if not args.policy_build and (args.grounded_state or args.reuse_physics_graphs or args.default_warp_control or args.servo_cubin
                                  or args.ppo_epochs is not None or args.timing_samples is not None):
        parser.error("select --policy-build to run the hosted comparison")
    from verify_walking_step import check_gpu_versions

    check_gpu_versions()
    env, policy = timed_walking_environment(args)
    try:
        with torch.inference_mode(), wp.ScopedDevice(env.unwrapped.sim.wp_device):
            capture(args, env, policy)
    finally:
        env.close()


if __name__ == "__main__":
    main()
