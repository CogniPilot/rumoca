"""Check and time a free-flight probe on an exported CUDA model."""
import argparse
import ctypes as c
import json
import os
from pathlib import Path
import re
import statistics
import sys

os.environ["MUJOCO_GL"] = "disable"
import mujoco
import mujoco_warp as mjw
import numpy as np
import torch
import warp as wp

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("export", type=Path)
parser.add_argument("scene", type=Path)
parser.add_argument("--reference", type=Path, required=True, help="mujoco.json from prepare_walk_probe.py")
parser.add_argument("--worlds", type=int, default=4096)
parser.add_argument("--profile-only", action="store_true")
parser.add_argument("--dynamics-only", action="store_true", help="also disable reference sensors")
args = parser.parse_args()
if args.worlds < 1:
    parser.error("worlds must be positive")
root = args.export.resolve()
reference_state = json.loads(args.reference.read_text())
scene_path = args.scene.resolve()
prefix = "PollenWalkInertiaProbe"
source = (root / "generated" / f"{prefix}_ode.cu").read_text()
y_stride = int(re.search(r"_Y_LEN (\d+)", source)[1])
p_stride = int(re.search(r"_P_LEN (\d+)", source)[1])
names = re.findall(r'"([^"]+)"', re.search(r'_y_names\[\d+\] = \{([^}]+)\}', source)[1])
q_slot = names.index("qNext[1]")
v_slot = names.index("vNext[1]")
if names[q_slot:q_slot + 22] != [f"qNext[{i}]" for i in range(1, 23)]:
    raise RuntimeError("Noncontiguous position results")
if names[v_slot:v_slot + 21] != [f"vNext[{i}]" for i in range(1, 22)]:
    raise RuntimeError("Noncontiguous velocity results")

driver = c.CDLL("libcuda.so.1")
torch.cuda.init()
wp.init()
torch_stream = torch.cuda.Stream()
warp_stream = wp.stream_from_torch(torch_stream)

def call(name, *args):
    status = getattr(driver, name)(*args)
    if status:
        description = c.c_char_p()
        driver.cuGetErrorString(status, c.byref(description))
        raise RuntimeError(f"{name} failed: {description.value!r}")

module = c.c_void_p()
call("cuModuleLoad", c.byref(module), os.fsencode(root / "probe.cubin"))

def entry(suffix):
    function = c.c_void_p()
    call("cuModuleGetFunction", c.byref(function), module, f"{prefix}_{suffix}".encode())
    return function

def measure(step, reset, steps, use_warp_capture=False):
    reset()
    torch_stream.synchronize()
    if use_warp_capture:
        capture = wp.ScopedCapture(stream=warp_stream)
    else:
        graph = torch.cuda.CUDAGraph()
        capture = torch.cuda.graph(graph, stream=torch_stream)
    with capture:
        for _ in range(steps):
            step()
    replay = (lambda: wp.capture_launch(capture.graph, stream=warp_stream)) if use_warp_capture else graph.replay
    samples = []
    for attempt in range(13):
        reset()
        replay()
        torch_stream.synchronize()
        reset()
        start = torch.cuda.Event(enable_timing=True)
        stop = torch.cuda.Event(enable_timing=True)
        start.record(torch_stream)
        replay()
        stop.record(torch_stream)
        stop.synchronize()
        if attempt > 2:
            samples.append(start.elapsed_time(stop) * 1000 / steps)
    return samples

worlds = args.worlds
block = 32
grid = (worlds + block - 1) // block
ticks = 2 if args.profile_only else 24
with torch.cuda.stream(torch_stream), wp.ScopedStream(warp_stream):
    y = torch.empty((worlds, y_stride), device="cuda", dtype=torch.float64)
    p = torch.empty((worlds, p_stride), device="cuda", dtype=torch.float64)
    status = torch.empty((worlds,), device="cuda", dtype=torch.int32)
    start_y = entry("load_starts_batch")
    initialize = entry("initialize_batch")
    refresh = entry("refresh_batch")
    device_stream = c.c_void_p(torch_stream.cuda_stream)
    shape = (c.c_int(y_stride), c.c_int(p_stride), c.c_int(worlds))
    y_pointers = (c.c_uint64(y.data_ptr()), c.c_uint64(p.data_ptr()))
    step_parameters = (c.c_double(0), *y_pointers, c.c_uint64(status.data_ptr()), *shape)

    def launch(kernel, values):
        arguments = (c.c_void_p * len(values))(*(c.addressof(value) for value in values))
        call("cuLaunchKernel", kernel, grid, 1, 1, block, 1, 1, 0, device_stream, arguments, None)

    def rumoca_reset():
        launch(start_y, (*y_pointers, *shape))
        launch(initialize, step_parameters)

    rumoca_reset()
    q, v, effort = [np.array(reference_state[key]) for key in ("q_start", "v_start", "effort")]
    starts = p[0].cpu().numpy()

    def input_slot(values):
        matches = np.flatnonzero((np.lib.stride_tricks.sliding_window_view(starts, len(values)) == values).all(axis=1))
        if len(matches) != 1:
            raise RuntimeError("The initialized input does not have one matching contiguous range")
        return int(matches[0])

    position_input, velocity_input, effort_input = map(input_slot, (q, v, effort))
    ranges = sorted((slot, slot + len(values)) for slot, values in (
        (position_input, q), (velocity_input, v), (effort_input, effort),
    ))
    if any(end > next_start for (_, end), (next_start, _) in zip(ranges, ranges[1:])):
        raise RuntimeError("The initialized input ranges overlap")
    model = mujoco.MjModel.from_binary_path(str(scene_path))
    model.opt.disableflags |= (
        mujoco.mjtDisableBit.mjDSBL_CONSTRAINT | mujoco.mjtDisableBit.mjDSBL_ACTUATION
    )
    if args.dynamics_only:
        model.opt.disableflags |= mujoco.mjtDisableBit.mjDSBL_SENSOR
    mjdata = mujoco.MjData(model)
    mjdata.qpos[:] = q
    mjdata.qvel[:] = v
    mjdata.qfrc_applied[:] = effort
    gpu_model = mjw.put_model(model)
    gpu_model.opt.run_collision_detection = False
    data = mjw.put_data(model, mjdata, nworld=worlds, nconmax=1, njmax=8)
    warp_q = wp.array(np.tile(q, (worlds, 1)), dtype=wp.float32)
    warp_v = wp.array(np.tile(v, (worlds, 1)), dtype=wp.float32)
    warp_effort = wp.array(np.tile(effort, (worlds, 1)), dtype=wp.float32)

    def warp_reset():
        wp.copy(data.qpos, warp_q)
        wp.copy(data.qvel, warp_v)
        wp.copy(data.qfrc_applied, warp_effort)
        data.qacc_warmstart.zero_()
        data.time.zero_()

    def rumoca_step():
        launch(refresh, step_parameters)
        p[:, position_input:position_input + 22].copy_(y[:, q_slot:q_slot + 22])
        p[:, velocity_input:velocity_input + 21].copy_(y[:, v_slot:v_slot + 21])

    def warp_step():
        mjw.step(gpu_model, data)

    rumoca_reset()
    warp_reset()
    errors = dict(q=0.0, v=0.0, warp_cpu_q=0.0, warp_cpu_v=0.0)
    traces = {name: [] for name in ("rumoca_q", "rumoca_v", "warp_q", "warp_v", "cpu_q", "cpu_v")}
    for _ in range(ticks):
        rumoca_step()
        warp_step()
        mujoco.mj_step(model, mjdata)
        torch_stream.synchronize()
        if int(status.abs().max()) != 0:
            raise RuntimeError("A Rumoca lane failed its refresh")
        observed_states = {
            "rumoca_q": y[:, q_slot:q_slot + 22].cpu().numpy(),
            "rumoca_v": y[:, v_slot:v_slot + 21].cpu().numpy(),
            "warp_q": data.qpos.numpy(),
            "warp_v": data.qvel.numpy(),
        }
        for tag, name, reference in [
            ("q", "rumoca_q", mjdata.qpos),
            ("v", "rumoca_v", mjdata.qvel),
            ("warp_cpu_q", "warp_q", mjdata.qpos),
            ("warp_cpu_v", "warp_v", mjdata.qvel),
        ]:
            observed = observed_states[name]
            if not np.isfinite(observed).all():
                raise RuntimeError(f"Nonfinite {tag}")
            errors[tag] = max(errors[tag], float(np.abs(reference - observed).max()))
        if not args.profile_only:
            for name, values in observed_states.items():
                traces[name].append(values[:8].copy())
            traces["cpu_q"].append(mjdata.qpos.copy())
            traces["cpu_v"].append(mjdata.qvel.copy())
    print("trajectory maximum errors", errors, flush=True)
    if any(error > 1e-5 for error in errors.values()):
        raise RuntimeError("The flight trajectory exceeds the 1e-5 absolute tolerance")
    if args.profile_only:
        sys.exit(0)
    np.savez_compressed(root / "flight-trace.npz", **{name: np.stack(rows) for name, rows in traces.items()})
    samples = {
        "rumoca": measure(rumoca_step, rumoca_reset, ticks),
        "mujoco_warp": measure(warp_step, warp_reset, ticks, use_warp_capture=True),
    }
    medians = {name: statistics.median(values) for name, values in samples.items()}
    report = dict(
        worlds=worlds, ticks=ticks, task="pinned flat walking rig, prescribed efforts, constraints off",
        gpu=torch.cuda.get_device_name(0), errors=errors,
        reference_sensors=not args.dynamics_only,
        timings_us=samples, median_batch_step_us=medians,
        rumoca_speedup=medians["mujoco_warp"] / medians["rumoca"],
    )
    print(json.dumps(report, indent=2))
    timing_file = "timing-dynamics-only.json" if args.dynamics_only else "timing.json"
    (root / timing_file).write_text(json.dumps(report, indent=2) + "\n")
