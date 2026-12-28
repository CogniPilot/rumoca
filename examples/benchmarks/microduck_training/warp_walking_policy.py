# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Comparison only. Bind the same generated task, BAM and PPO to stock Warp physics."""

import ctypes as ct
from math import ceil
from time import perf_counter_ns

import mujoco_warp as mjw
from mujoco_warp._src.types import DeterminismType, OverflowType
import numpy as np
import warp as wp

from cuda_replay import Kernel, dimensions
from warp_newton_policy import STEPS, WarpUpdate, pointer

DECISIONS = STEPS // 4
JOINTS, HEADS, FEATURES = 15, 29, 32
STATE = ("qpos", "qvel", "qacc_warmstart", "time", "overflow")
ITERATION_LIMITS = int(OverflowType.ITERATIONS | OverflowType.LS_ITERATIONS)
UINT = ct.c_uint32


class Controller:
    """The last 14 actor rows are zero, matching the shared 29-action PPO deployment."""

    def __init__(self, args, sim, motors, supply, history):
        self.sim = sim
        self.data = data = sim.wp_data
        self.worlds = worlds = data.nworld
        if worlds != args.worlds:
            raise ValueError(f"expected {args.worlds} training worlds, got {worlds}")
        self.by_world = dimensions(ceil(worlds / 128), 128)
        self.by_motor = dimensions(ceil(worlds * HEADS / 128), 128)
        build = args.policy_build
        self.task = Kernel(build / "microduck_policy.cubin", "microduck_observe")
        self.target_fn = self.task.entry("microduck_target")
        self.reward_fn = self.task.entry("microduck_reward")
        self.actor = Kernel(build / "policy_actor.cubin", "hosted_policy_actor")
        self.servo = Kernel(args.servo_cubin, "MicroDuckServo")
        self.gearbox = self.servo.entry("MicroDuckGearboxRows")
        weights = np.fromfile(args.output / "policy_weights.bin", "<f8").reshape(HEADS, FEATURES)
        self.noise = np.fromfile(args.output / "policy_noise.bin", "<f8").reshape(DECISIONS, worlds, HEADS)
        if not np.isfinite(weights).all() or not np.isfinite(self.noise).all():
            raise ValueError("expected finite MicroDuck weights and noise")
        if weights[JOINTS:].any() or self.noise[:, :, JOINTS:].any():
            raise ValueError("nonzero MicroDuck padding")
        self.w = wp.array(np.pad(weights, ((0, 1), (0, 0))))
        self.eps = wp.array(self.noise)
        self.start = wp.zeros(worlds * HEADS, dtype=wp.float64)
        self.motor, self.supply, self.history = map(wp.array, (motors, supply, history))
        self.target = wp.empty((worlds, JOINTS), dtype=wp.float32)
        self.load = wp.empty(worlds, dtype=wp.float32)
        self.status = wp.zeros(1, dtype=wp.int32)
        # Warp keeps the latest state in one slot. Supply the assembled
        # gearbox history to the same servo at a fixed slot on every tick.
        self.cursor = wp.zeros(1, dtype=wp.int32)
        self.seeded = wp.ones(1, dtype=wp.int32)
        self.update = WarpUpdate(self, build, args.ppo_epochs, args.gradient_threads[0])
        self.restore = [(getattr(data, key), wp.clone(getattr(data, key))) for key in (*STATE, "ctrl")]
        model = sim.wp_model
        for array in (self.history, model.dof_damping, model.dof_frictionloss):
            self.restore.append((array, wp.clone(array)))
        for array, cols in ((data.qpos, 22), (data.qvel, 21), (data.ctrl, 15),
                            (model.dof_damping, 21), (model.dof_frictionloss, 21),
                            (data.qfrc_actuator, 21), (data.qfrc_constraint, 21), (data.qfrc_bias, 21)):
            if array.shape != (worlds, cols) or array.strides != (4 * cols, 4):
                raise ValueError(f"unexpected layout {array.shape} {array.strides}")
        forces = data.efc.force
        if (forces.shape[0] != worlds or forces.shape[1] < 64 or forces.strides[1] != 4
                or data.efc.id.shape != forces.shape or data.efc.id.strides != forces.strides):
            raise ValueError("unexpected constraint storage")

    def reset(self):
        for dst, src in self.restore:
            wp.copy(dst, src)
        self.status.zero_()
        self.update.reset()
        wp.synchronize()

    def previous_action(self, decision):
        return pointer(self.update.act, (decision - 1) * self.worlds * HEADS) if decision else pointer(self.start)

    def decide(self, decision):
        obs = pointer(self.update.obs, decision * self.worlds * FEATURES)
        action_offset = decision * self.worlds * HEADS
        self.task.launch(self.by_world, (pointer(self.data.qpos), pointer(self.data.qvel), obs, UINT(self.worlds)))
        self.actor.launch(self.by_motor, (
            pointer(self.w), obs, pointer(self.eps, action_offset), pointer(self.update.act, action_offset),
            UINT(self.worlds), UINT(HEADS), UINT(1), UINT(FEATURES), UINT(HEADS)))
        self.task.launch(self.by_world, (self.previous_action(decision), pointer(self.target),
                                         UINT(HEADS), UINT(self.worlds), UINT(1)), self.target_fn)

    def drive(self, step):
        d, m = self.data, self.sim.wp_model
        if step % 4 == 0:
            self.decide(step // 4)
        if step:
            self.servo.launch(self.by_world, (
                pointer(d.ctrl), pointer(d.qfrc_actuator), pointer(d.qfrc_bias), pointer(d.qfrc_constraint),
                pointer(d.efc.force), pointer(d.efc.id), pointer(self.history), pointer(self.status),
                UINT(d.efc.force.strides[0] // 4), UINT(self.worlds)), self.gearbox)
        self.servo.launch(self.by_world, (
            pointer(self.motor), pointer(self.supply), pointer(self.target), pointer(d.qpos),
            pointer(d.qvel), pointer(self.history), pointer(d.ctrl), pointer(m.dof_frictionloss),
            pointer(m.dof_damping), pointer(self.load), pointer(self.status), pointer(self.cursor),
            UINT(self.worlds), ct.c_uint64(0), ct.c_uint64(0), pointer(self.seeded)))

    def reward(self, step):
        if step % 4 == 3:
            decision = step // 4
            offset = decision * self.worlds
            self.task.launch(self.by_world, (
                pointer(self.data.qpos), pointer(self.data.qvel), pointer(self.update.act, offset * HEADS),
                self.previous_action(decision), pointer(self.update.reward, offset),
                pointer(self.update.done, offset), UINT(22), UINT(21), UINT(HEADS), UINT(self.worlds)),
                self.reward_fn)

    def capture(self):
        # Each tick includes its adjacent policy kernels on both engines.
        graphs = []
        for tick in range(STEPS):
            if tick % 4 in (1, 2) and tick > 1:
                graphs.append(graphs[1])
                continue
            with wp.ScopedCapture() as capture:
                if tick and tick % 4 == 0:
                    mjw.forward(self.sim.wp_model, self.data)
                self.drive(tick)
                mjw.step(self.sim.wp_model, self.data)
                self.reward(tick)
            graphs.append(capture.graph)
        return graphs

    def reuse_physics(self, mode=DeterminismType.ALL):
        """Keep just one copy of Warp's scratch buffers per physics graph."""
        sim = self.sim
        if (sim.wp_model.opt.deterministic != mode or sim.wp_data is not self.data
                or not sim.use_cuda_graph or sim.step_graph is None or sim.forward_graph is None):
            raise RuntimeError("expected live Mjlab step and forward graphs for the selected mode")
        # The three held ticks share the same target and current state pointers.
        with wp.ScopedCapture() as held:
            self.drive(1)
        graphs = []
        for decision in range(DECISIONS):
            if decision:
                graphs.append(sim.forward_graph)
            with wp.ScopedCapture() as drive:
                self.drive(4 * decision)
            graphs.extend((drive.graph, sim.step_graph))
            for _ in range(3):
                graphs.extend((held.graph, sim.step_graph))
            with wp.ScopedCapture() as reward:
                self.reward(4 * decision + 3)
            graphs.append(reward.graph)
        return graphs

    def record(self, servo, record, *, reuse_physics=False):
        for tick in range(STEPS):
            if tick and tick % 4 == 0:
                if reuse_physics:
                    wp.capture_launch(self.sim.forward_graph)
                else:
                    mjw.forward(self.sim.wp_model, self.data)
            self.drive(tick)
            servo.update(bam_history=self.history.numpy(), bam_target=self.target.numpy(),
                         bam_supply=self.supply.numpy(), bam_load=self.load.numpy())
            record()
            if not np.all(self.data.nf.numpy() == JOINTS):
                raise RuntimeError("expected all 15 dry friction rows")
            self.reward(tick)
        wp.capture_launch(self.update.graph)

    def check(self, trace):
        if self.status.numpy().any() or (self.data.overflow.numpy() & ~ITERATION_LIMITS).any():
            raise RuntimeError("reference controller or physics overflow")
        self.update.check(trace)
        for name, source in (("policy_observation", self.update.obs), ("policy_action", self.update.act),
                             ("policy_reward", self.update.reward), ("policy_terminal", self.update.done)):
            values = source.numpy()
            if not np.isfinite(values).all() or (name == "policy_terminal" and values.any()):
                raise RuntimeError(f"expected a finite uninterrupted rollout in {name}")
            if name in trace and not np.array_equal(values.view(np.uint64), trace[name].view(np.uint64)):
                raise RuntimeError(f"stock Warp replay differs in {name}")
            trace[name] = values.copy()
        for key in STATE:
            values = getattr(self.data, key).numpy()
            if not np.isfinite(values).all():
                raise RuntimeError(f"nonfinite stock Warp {key}")
            if key in trace and not np.array_equal(values.view(np.uint8), trace[key].view(np.uint8)):
                raise RuntimeError(f"stock Warp replay differs in final {key}")
            trace[key] = values.copy()

    def close(self):
        for kernel in (self.update.kernel, self.servo, self.actor, self.task):
            kernel.close()


def time_updates(controller, graphs, samples, trace=None, *, record_live=None):
    """Measure submission through synchronization after an untimed warmup."""
    elapsed = []
    label = "NONE (throughput only)" if trace is None else "ALL (bitwise)"
    print(f"Warp {label} live memory pool: {wp.get_mempool_used_mem_current('cuda:0')} bytes")
    for sample in range(samples + 1):
        controller.reset()
        start = perf_counter_ns()
        for graph in graphs:
            wp.capture_launch(graph)
        wp.capture_launch(controller.update.graph)
        wp.synchronize()
        duration = perf_counter_ns() - start
        # The optional stock control can produce different trajectories.
        # Validate finiteness and uninterrupted episodes on every sample.
        current = {} if trace is None else trace
        controller.check(current)
        if sample == samples and record_live is not None:
            record_live.mkdir()
            for key in ("policy_observation", "policy_action", "policy_reward", "policy_terminal",
                        "ppo_weights", "ppo_first", "ppo_second", "qpos", "qvel", "qacc_warmstart"):
                current[key].tofile(record_live / f"{key}.bin")
        if sample:
            elapsed.append(duration)
            print(f"Warp {label} walking + PPO sample {sample}: {duration / 1e6:.6f} ms")
    return np.asarray(elapsed, dtype="<u8")


def compare(args, sim, motors, supply, history, servo, record):
    controller = Controller(args, sim, motors, supply, history)
    try:
        graphs = controller.reuse_physics() if args.reuse_physics_graphs else controller.capture()
        widths = {"ALL": controller.update.gradient_threads}
        submissions = len(graphs) + 1  # One update graph after the rollout.
        np.array([submissions], dtype="<u4").tofile(args.output / "warp_submissions.bin")
        if args.reuse_physics_graphs:
            print(f"Warp ALL reuses Mjlab step and forward graphs, {len(graphs) + 1} submissions including PPO")
        controller.reset()
        controller.record(servo, record, reuse_physics=args.reuse_physics_graphs)
        trace = {}
        controller.check(trace)
        elapsed = time_updates(controller, graphs, args.timing_samples, trace)
        for key, values in trace.items():
            if key not in STATE:
                np.asarray(values).tofile(args.output / f"{key}.bin")
        elapsed.tofile(args.output / "warp_ns.bin")
        if args.default_warp_control:
            del graphs, trace
            controller.update.select_gradient_width(args.gradient_threads[1])
            widths["NONE"] = controller.update.gradient_threads
            sim.wp_model.opt.deterministic = DeterminismType.NONE
            if args.reuse_physics_graphs:
                # Recapture after switching reductions so the default run
                # cannot accidentally execute the deterministic physics.
                sim.create_graph()
                graphs = controller.reuse_physics(DeterminismType.NONE)
            else:
                graphs = controller.capture()
            if len(graphs) + 1 != submissions:
                raise RuntimeError("Warp reduction modes changed the graph submission count")
            default = time_updates(controller, graphs, args.timing_samples, record_live=args.record_live)
            default.tofile(args.output / "warp_default_ns.bin")
        return widths
    finally:
        sim.wp_model.opt.deterministic = DeterminismType.ALL
        controller.close()
