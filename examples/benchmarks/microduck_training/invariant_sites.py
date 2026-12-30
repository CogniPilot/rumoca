# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Hoist immutable world-body site transforms out of the Pollen physics graphs.

The original MuJoCo Warp 3.8.1 kinematics and site kernels do all arithmetic.
Each live site range is a strided view of the original buffers. Its local
thread index maps to the original site id by adding the range's starting id.
No site ids, scene coordinates, sensors or observation indices change.
"""

import argparse
from contextlib import contextmanager, nullcontext
from copy import copy
from importlib.metadata import version
import json
from statistics import median
from unittest.mock import patch

import numpy as np
import warp as wp
from mujoco_warp._src import smooth


def _check_writers(env):
    from mjlab.envs.mdp import events
    from mjlab.envs.mdp.dr import body, geom, joint
    from mjlab_microduck.tasks import mdp

    # Some events have no declared writes. Only admit the audited callbacks
    # of the flat task, including its reset-time inertia recomputation.
    allowed = {
        events.reset_root_state_uniform, events.reset_joints_by_offset,
        events.push_by_setting_velocity, geom.geom_friction, joint.encoder_bias,
        body.body_com_offset, body.pseudo_inertia, joint.joint_armature,
        mdp.expand_bam_friction_fields, mdp.reset_action_history, mdp.randomize_bam_friction,
    }
    manager = env.event_manager
    for terms in manager.active_terms.values():
        for name in terms:
            if manager.get_term_cfg(name).func not in allowed:
                raise ValueError(f"Unaudited event {name} could write site transforms")
    writes = env.sim.expanded_fields | set(manager.domain_randomization_fields)
    if writes.intersection({"site_pos", "site_quat", "site_bodyid", "body_branches"}):
        raise ValueError("Site transforms or topology are randomized")


def _signature(model, data):
    # io.put_model excludes body 0 from every kinematics branch. reset_data
    # never writes these site outputs or the world pose. smooth.kinematics
    # owns the outputs in both forward.fwd_position and io.set_const_0.
    if model.site_pos.shape != (1, model.nsite) or model.site_quat.shape != (1, model.nsite):
        raise ValueError("Expected unexpanded site parameters")
    if np.any(model.body_branches.numpy() <= 0):
        raise ValueError("World pose is not invariant under forward kinematics")
    values = [
        model.body_branches.numpy(), model.site_bodyid.numpy(),
        model.site_pos.numpy(), model.site_quat.numpy(),
    ]
    for source in (data.xpos, data.xquat):
        world = source.numpy()[:, 0]
        if not np.isfinite(world).all() or world.tobytes() != world[:1].tobytes() * data.nworld:
            raise ValueError("Expected a shared, finite world-body pose")
        values.append(world)
    return tuple(value.tobytes() for value in values)


def _ranges(mask):
    """Return half-open contiguous runs of true lanes in the live-id table."""
    edges = np.flatnonzero(np.diff(np.r_[False, mask, False]))
    return [(int(i), int(j)) for i, j in edges.reshape(-1, 2)]


def _views(model, data, start, end):
    inputs = [
        model.site_bodyid[start:end], model.site_pos[:, start:end], model.site_quat[:, start:end],
        data.xpos, data.xquat,
    ]
    outputs = [data.site_xpos[:, start:end], data.site_xmat[:, start:end]]
    for owner, view in zip(
        (model.site_bodyid, model.site_pos, model.site_quat, data.site_xpos, data.site_xmat),
        (*inputs[:3], *outputs), strict=True,
    ):
        if view.strides != owner.strides or view.ptr != owner.ptr + start * owner.strides[-1]:
            raise ValueError("Expected site-axis views preserving world strides")
    return (data.nworld, end - start), inputs, outputs


def _transform(groups):
    for dim, inputs, outputs in groups:
        wp.launch(smooth._site_local_to_global, dim=dim, inputs=inputs, outputs=outputs)


def _raw(array):
    import torch

    return wp.to_torch(array).view(torch.int32)


def _require_same(expected, actual, label):
    import torch

    if expected.shape != actual.shape or not torch.equal(expected, actual):
        raise AssertionError(f"{label} differs at the bit level")


class SiteSchedule:
    def __init__(self, model, data):
        self.model, self.data = model, data
        self.original = smooth.kinematics
        self.signature = _signature(model, data)
        self.owners = self._owners()
        body_ids = model.site_bodyid.numpy()
        if (body_ids.shape != (model.nsite,) or np.any(body_ids < 0)
                or np.any(body_ids >= model.nbody)):
            raise ValueError("Invalid site ownership")
        fixed = _ranges(body_ids == 0)
        live = _ranges(body_ids != 0)
        if not fixed or not live:
            raise ValueError("Expected both invariant and moving sites")
        self.fixed = [_views(model, data, *span) for span in fixed]
        self.live = [_views(model, data, *span) for span in live]
        self.full = [_views(model, data, 0, model.nsite)]
        static_count = int(np.count_nonzero(body_ids == 0))
        self.info = {
            "worlds": data.nworld, "sites": model.nsite,
            "fixed_sites": static_count, "live_ranges": live,
            "avoided_store_bytes_per_call": data.nworld * static_count * (3 + 9) * 4,
            "captured_calls": 0, "eager_calls": 0,
        }

    def _owners(self):
        m, d = self.model, self.data
        arrays = (m.site_bodyid, m.site_pos, m.site_quat, m.body_branches,
                  d.xpos, d.xquat, d.site_xpos, d.site_xmat)
        return tuple((a.ptr, a.shape, a.strides) for a in arrays)

    def prepare(self):
        _transform(self.fixed)
        wp.synchronize_stream()
        self.reference = [
            _raw(output)[:1].clone() for _, _, outputs in self.fixed for output in outputs
        ]

    def verify(self):
        wp.synchronize_stream()
        if self.owners != self._owners() or self.signature != _signature(self.model, self.data):
            raise ValueError("Site inputs or world-body pose changed")
        observed = (_raw(a) for _, _, outputs in self.fixed for a in outputs)
        for first, full in zip(self.reference, observed, strict=True):
            _require_same(first.expand_as(full), full, "Invariant output")

    def kinematics(self, m, d):
        if m is not self.model or d is not self.data:
            return self.original(m, d)
        if self.owners != self._owners():
            raise ValueError("A site buffer changed after scheduling")
        self.info["captured_calls" if wp.get_stream().is_capturing else "eager_calls"] += 1
        # Only the final site launch of kinematics reads these five fields
        # and nsite. The preceding body and geometry launches keep all inputs.
        local, view = copy(m), copy(d)
        (_, local.nsite), sources, outputs = self.live[0]
        local.site_bodyid, local.site_pos, local.site_quat = sources[:3]
        view.site_xpos, view.site_xmat = outputs
        self.original(local, view)
        _transform(self.live[1:])


@contextmanager
def invariant_sites(env):
    """Apply only to this environment, including its eager set_const_0 calls."""
    pins = {"mujoco-warp": "3.8.1", "warp-lang": "1.12.0", "mjlab": "1.3.0"}
    if any(version(name) != expected for name, expected in pins.items()):
        raise ValueError("The audited site owner requires the pinned Pollen environment")
    _check_writers(env)
    sim = env.sim
    if not sim.use_cuda_graph:
        raise ValueError("Expected the upstream CUDA graph path")
    with wp.ScopedDevice(sim.wp_device):
        schedule = SiteSchedule(sim.wp_model, sim.wp_data)
        schedule.prepare()
        try:
            with patch.object(smooth, "kinematics", schedule.kinematics):
                sim.create_graph()
                if schedule.info["captured_calls"] != 2:
                    raise RuntimeError("Expected a site launch in each of step and forward")
                yield schedule.info
                _check_writers(env)
                schedule.verify()
        finally:
            sim.create_graph()


def _time_sites(plan):
    """Time the unchanged stock transform on full versus live index domains."""
    calls = min(128, max(2, (1 << 27) // (plan.model.nsite * plan.data.nworld)))
    graphs = {}
    for key, groups in (("full", plan.full), ("live", plan.live)):
        with wp.ScopedCapture() as capture:
            for _ in range(calls):
                _transform(groups)
        graphs[key] = capture.graph
        wp.capture_launch(capture.graph)
    wp.synchronize_stream()
    start, stop = wp.Event(enable_timing=True), wp.Event(enable_timing=True)
    samples = {key: [] for key in graphs}
    for i in range(8):
        for key in (list(graphs) if i % 2 == 0 else list(reversed(graphs))):
            wp.record_event(start)
            wp.capture_launch(graphs[key])
            wp.record_event(stop)
            wp.synchronize_event(stop)
            samples[key].append(wp.get_event_elapsed_time(start, stop) * 1000 / calls)
    return {
        "calls_per_graph": calls, "samples_us": samples,
        "median_us": {key: median(values) for key, values in samples.items()},
    }


def _validate_frame(plan, scratch):
    dim, inputs, outputs = plan.full[0]
    wp.launch(smooth._site_local_to_global, dim=dim, inputs=inputs, outputs=scratch)
    wp.synchronize_stream()
    total = 0
    for reference, live in zip(scratch, outputs, strict=True):
        left, right = _raw(reference), _raw(live)
        _require_same(left, right, "Site transform")
        total += left.numel()
    return total


def _probe(env, args):
    import torch

    env.reset()
    generator = torch.Generator(device="cuda:0").manual_seed(42)
    with wp.ScopedDevice(env.sim.wp_device):
        plan = SiteSchedule(env.sim.wp_model, env.sim.wp_data)
        scratch = [wp.empty_like(a) for a in plan.full[0][2]]
        with invariant_sites(env) as result:
            env.reset()
            compared = _validate_frame(plan, scratch)
            for tick in range(args.ticks):
                if tick == args.ticks // 2:
                    env.reset(env_ids=torch.arange(0, args.worlds, 2, device="cuda:0"))
                    compared += _validate_frame(plan, scratch)
                action = torch.randn(
                    (args.worlds, env.action_manager.total_action_dim),
                    device="cuda:0", generator=generator,
                )
                env.step(action)
                compared += _validate_frame(plan, scratch)
            result.update(control_ticks=args.ticks, compared_floats=compared, differing_bits=0)
            if args.time_sites:
                result["site_transform"] = _time_sites(plan)
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--worlds", type=int, default=16)
    parser.add_argument("--ticks", type=int, default=8)
    parser.add_argument("--time-sites", action="store_true")
    parser.add_argument("--batch-initial-worlds", action="store_true")
    args = parser.parse_args()
    if args.worlds < 1 or args.ticks < 1:
        parser.error("worlds and ticks must be positive")

    import torch
    from evaluate import FLAT_WALKING
    from initial_worlds import batched_put_data
    from mjlab.scripts import train

    config = train.TrainConfig.from_task(FLAT_WALKING)
    config.env.scene.num_envs = args.worlds
    config.env.seed = 42
    torch.manual_seed(42)
    with batched_put_data() if args.batch_initial_worlds else nullcontext() as setup:
        env = train.ManagerBasedRlEnv(cfg=config.env, device="cuda:0")
    try:
        print(json.dumps({"task": FLAT_WALKING, "setup": setup, **_probe(env, args)}))
    finally:
        env.close()


if __name__ == "__main__":
    main()
