# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation

"""Check generated ordering and Euler kernels on the Mjlab flat walking task."""

import argparse
from contextlib import closing, nullcontext
from dataclasses import asdict, is_dataclass
from hashlib import file_digest
import json
from pathlib import Path
import re

import torch
import mujoco_warp as mjw
from mujoco_warp._src.types import DeterminismType
import warp as wp
from mjlab.scripts import train

from binned_reduce_warp import counter_entry, reduce_kind
from compare_cuda_graphs import compare
from contact_order_warp import ContactOrderStage
from cuda_replay import write_graph_dot
from microduck_euler_warp import replace_euler
from reference import GPU_PACKAGES, check_gpu_versions
from scatter_graph_reference import add_scatter_arguments, open_scatter_stage, validate_scatter_arguments
from warp_deployment import module_artifacts

TASK = "Mjlab-Velocity-Flat-MicroDuck"
DATA_FIELDS = (
    "time", "ctrl", "qpos", "qvel", "qacc", "qacc_smooth", "qacc_warmstart", "qfrc_bias",
    "qfrc_passive", "qfrc_actuator", "qfrc_smooth", "qfrc_constraint", "actuator_length",
    "actuator_force", "sensordata", "M", "qLD", "cdof", "cdof_dot", "cinert", "xpos", "xquat",
    "xipos", "xiquat", "cvel", "crb", "nacon", "nefc", "solver_niter",
)
CONTACT_FIELDS = (
    "worldid", "geom", "dim", "pos", "frame", "dist", "efc_address", "type", "friction",
)
ROW_FIELDS = ("type", "id", "pos", "vel", "D", "aref", "force")
KERNEL_LAUNCH = re.compile(r"(\w+)\\<\\<\\<(\d+),(\d+),\d+\\>\\>\\>")


def device_arrays(record):
    for field in vars(record).values():
        if isinstance(field, wp.array) and field.size:
            yield field
        elif is_dataclass(field):
            yield from device_arrays(field)


def live_fields(data):
    values = {}
    for name in DATA_FIELDS:
        array = getattr(data, name)
        if array.size:
            values[name] = wp.to_torch(array).clone()
    count = min(int(values["nacon"].item()), data.naconmax)
    for name in CONTACT_FIELDS:
        values[f"contact.{name}"] = wp.to_torch(getattr(data.contact, name))[:count].clone()
    live = torch.arange(data.njmax, device=values["nefc"].device) < values["nefc"][:, None]
    for name in ROW_FIELDS:
        values[f"efc.{name}"] = wp.to_torch(getattr(data.efc, name))[:, :data.njmax][live]
    return values, count, values["efc.type"].numel()


def differing_fields(expected, actual):
    different = []
    same_shape = {}
    for name, left in expected.items():
        right = actual[name]
        if left.shape != right.shape:
            different.append(name)
            continue
        if left.dtype == torch.float32:
            left, right = left.view(torch.int32), right.view(torch.int32)
        same_shape[name] = (left == right).all()
    if same_shape:
        equality = torch.stack(list(same_shape.values())).tolist()
        different.extend(name for name, equal in zip(same_shape, equality, strict=True) if not equal)
    return different


def capture_motion(action, binned_apply):
    capture_branches = binned_apply.capture_branches() if binned_apply is not None else nullcontext(())
    with capture_branches as branches, wp.ScopedCapture() as capture:
        action()
    if binned_apply is not None:
        binned_apply.replace(capture.graph, branches)
    return capture.graph


def capture_candidate(sim, args, *, replace_forward=False, binned_apply=None):
    reference = args.output / "contact-warp.dot"
    write_graph_dot(sim.step_graph, reference)
    launches = [
        dict(kernel=name, gridX=int(grid), blockX=int(block))
        for name, grid, block in KERNEL_LAUNCH.findall(reference.read_text())
    ]
    deployment = dict(worlds=sim.wp_data.nworld, kernel_launches=launches)
    ordering = ContactOrderStage(sim.wp_model, sim.wp_data, args.contact_order, deployment,
                                 args.constraint_primary)
    with replace_euler(args.euler, steps=1), ordering.replace():
        step_graph = capture_motion(lambda: mjw.step(sim.wp_model, sim.wp_data), binned_apply)
        if replace_forward:
            sim.forward_graph = capture_motion(lambda: mjw.forward(sim.wp_model, sim.wp_data), binned_apply)
    write_graph_dot(step_graph, args.output / "contact-rumoca.dot")
    graph = compare(args.output, "contact", include_entries=True)
    if not graph["static_deployment_matches"]:
        raise RuntimeError(f"Unexpected walking graph deployment: {graph}")
    replacements = graph["replaced_entries"]
    binned = [row for row in replacements if row["rumoca"].startswith("rumoca_apply_binned_float_")]
    reduced = [row for row in replacements if reduce_kind(row["rumoca"]) is not None]
    indexed = [row for row in replacements if "rumoca_init_record_indices_kernel" in row["rumoca"]]
    prefixes = [row for row in replacements if "DeviceScanKernel" in row["rumoca"] and "RumocaCounterPrefixOp" in row["rumoca"]]
    counters = [row for row in replacements if counter_entry(row["rumoca"], generated=True) is not None]
    auxiliary = [
        row for row in replacements if args.native_scatter and (
            "DeviceRadixSort" in row["rumoca"]
            or ("DeviceCompactInitKernel" in row["rumoca"] and "Binned" in row["rumoca"])
            or ("DeviceScanInitKernel" in row["rumoca"] and "RumocaCounterPrefixOp" in row["rumoca"])
            or "rumoca_fill_value_kernel" in row["rumoca"]
            or ("DeviceScan" in row["rumoca"] and "RumocaStridedIterator" in row["rumoca"])
        )
    ]
    other_replacements = len(replacements) - sum(map(len, (binned, reduced, indexed, prefixes, counters, auxiliary)))
    if other_replacements != 12 or bool(binned) != (binned_apply is not None):
        raise RuntimeError(f"Unexpected walking kernel replacements: {graph}")
    graph["binned_apply_nodes_replaced"] = sum(row["launches"] for row in binned)
    graph["binned_reduce_nodes_replaced"] = sum(row["launches"] for row in reduced)
    graph["binned_record_index_nodes_replaced"] = sum(row["launches"] for row in indexed)
    graph["binned_counter_prefix_nodes_replaced"] = sum(row["launches"] for row in prefixes)
    graph["binned_counter_nodes_replaced"] = {
        counter_entry(row["rumoca"], generated=True): row["launches"] for row in counters
    }
    if args.native_scatter:
        graph.update(
            scatter_radix_nodes_replaced=sum(row["launches"] for row in auxiliary if "DeviceRadixSort" in row["rumoca"]),
            binned_reduce_init_nodes_replaced=sum(row["launches"] for row in auxiliary if "DeviceCompactInitKernel" in row["rumoca"]),
            binned_counter_scan_init_nodes_replaced=sum(row["launches"] for row in auxiliary if "DeviceScanInitKernel" in row["rumoca"] and "RumocaCounterPrefixOp" in row["rumoca"]),
            buffer_fill_nodes_replaced=sum(row["launches"] for row in auxiliary if "rumoca_fill_value_kernel" in row["rumoca"]),
            strided_scan_init_nodes_replaced=sum(row["launches"] for row in auxiliary if "DeviceScanInitKernel" in row["rumoca"] and "RumocaStridedIterator" in row["rumoca"]),
            strided_scan_nodes_replaced=sum(row["launches"] for row in auxiliary if "DeviceScanKernel" in row["rumoca"] and "RumocaStridedIterator" in row["rumoca"]),
        )
    return step_graph, graph


class StepComparison:
    def __init__(self, data, reference, candidate):
        self.data = data
        self.reference = reference
        self.candidate = candidate
        self.backup = [(array, wp.empty_like(array)) for array in device_arrays(data)]
        self.substeps = 0
        self.bit_exact_values = 0
        self.max_contacts = 0
        self.live_rows = 0
        self.failure = None

    def restore(self):
        for array, copy in self.backup:
            wp.copy(array, copy)

    def step(self):
        self.substeps += 1
        for array, copy in self.backup:
            wp.copy(copy, array)
        wp.capture_launch(self.reference)
        expected, contacts, rows = live_fields(self.data)
        self.restore()
        wp.capture_launch(self.candidate)
        actual, _, _ = live_fields(self.data)
        different = differing_fields(expected, actual)
        if different:
            self.restore()
            wp.capture_launch(self.reference)
            replicate, _, _ = live_fields(self.data)
            self.failure = dict(substep=self.substeps, fields=different,
                                stock_repeat_fields=differing_fields(expected, replicate))
            raise ArithmeticError("MicroDuck step mismatch")
        self.bit_exact_values += sum(value.numel() for value in expected.values())
        self.max_contacts = max(self.max_contacts, contacts)
        self.live_rows += rows


def walking_environment(args):
    train.configure_torch_backends()
    config = train.TrainConfig.from_task(TASK)
    config.env.seed = args.seed
    config.agent.seed = args.seed
    config.env.scene.num_envs = args.worlds
    config.env.sim.mujoco.integrator = "euler"
    environment = train.ManagerBasedRlEnv(cfg=config.env, device="cuda:0")
    wrapped = train.RslRlVecEnvWrapper(environment, clip_actions=config.agent.clip_actions)
    runner_type = train.load_runner_cls(TASK) or train.MjlabOnPolicyRunner
    runner = runner_type(wrapped, asdict(config.agent), device="cuda:0")
    runner.load(str(args.checkpoint), map_location="cuda:0")
    return wrapped, runner.get_inference_policy(device="cuda:0")


def replay(args, environment, policy):
    simulation = environment.unwrapped.sim
    if not simulation.use_cuda_graph:
        raise RuntimeError("The walking replay requires CUDA graphs")
    simulation.wp_model.opt.deterministic = DeterminismType.ALL
    simulation.create_graph()
    with wp.ScopedDevice(simulation.wp_device), torch.inference_mode():
        stage = (
            closing(open_scatter_stage(args))
            if args.binned_apply_cubin else nullcontext()
        )
        with stage as binned_apply:
            candidate, graph = capture_candidate(simulation, args, binned_apply=binned_apply)
            data = simulation.wp_data
            check = StepComparison(data, simulation.step_graph, candidate)
            simulation.step = check.step
            resets = 0
            completed = 0
            try:
                observation, _ = environment.unwrapped.reset(seed=args.seed)
                for _ in range(args.steps):
                    observation, _, done, _ = environment.step(policy(observation))
                    resets += int(torch.count_nonzero(done))
                    completed += 1
            except ArithmeticError:
                if check.failure is None:
                    raise
    return dict(task=TASK, seed=args.seed, world_count=data.nworld, policy_steps=completed,
                substeps=check.substeps, bit_exact_values=check.bit_exact_values,
                max_contacts=check.max_contacts, live_rows=check.live_rows, resets=resets,
                failure=check.failure, njmax=data.njmax, naconmax=data.naconmax,
                gpu=simulation.wp_device.name, packages=GPU_PACKAGES, graph=graph,
                fixture=dict(cuda_sm=simulation.wp_device.arch))


def add_preamble_arguments(parser):
    parser.add_argument("--contact-order", type=Path, required=True)
    parser.add_argument("--constraint-primary", type=Path, required=True)
    parser.add_argument("--euler", type=Path, required=True)
    add_scatter_arguments(parser)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("checkpoint", type=Path)
    parser.add_argument("output", type=Path)
    add_preamble_arguments(parser)
    parser.add_argument("--worlds", type=int, default=128)
    parser.add_argument("--steps", type=int, default=192)
    parser.add_argument("--seed", type=int, default=17)
    parser.add_argument("--record-cubins", action="store_true",
                        help="Use a fresh Warp cache and record the reference cubin digests")
    args = parser.parse_args()
    validate_scatter_arguments(parser, args)
    if args.worlds <= 0 or args.steps <= 0:
        parser.error("World and step counts must be positive")
    check_gpu_versions()
    args.output.mkdir()
    cache = args.output.resolve() / "warp-cache"
    if args.record_cubins:
        wp.config.kernel_cache_dir = str(cache)
    environment, policy = walking_environment(args)
    try:
        report = replay(args, environment, policy)
    finally:
        environment.close()
    if args.record_cubins:
        entries = [dict(kernel=row["warp"]) for row in report["graph"]["replaced_entries"]]
        report["warp_modules"] = module_artifacts(cache, entries, report["fixture"]["cuda_sm"])
    for name in ("checkpoint", "contact_order", "constraint_primary", "euler", "binned_apply_cubin",
                 "binned_reduce_cubin", "native_scatter", "scatter_radix_cubin", "scatter_counter_cubin"):
        path = getattr(args, name)
        if path is not None:
            with path.open("rb") as stream:
                report[f"{name}_sha256"] = file_digest(stream, "sha256").hexdigest()
    (args.output / "result.json").write_text(json.dumps(report, indent=2) + "\n")
    print(json.dumps(report), flush=True)
    if report["failure"] or not report["max_contacts"] or not report["live_rows"]:
        raise SystemExit("MicroDuck walking replay did not establish contact parity")


if __name__ == "__main__":
    main()
