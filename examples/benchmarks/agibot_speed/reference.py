"""Measure MuJoCo and MuJoCo Warp on the pinned AgiBot reference."""
import argparse
from importlib.metadata import version
import json
from pathlib import Path
from time import thread_time_ns
import xml.etree.ElementTree as ET

import mujoco
import numpy as np

STEPS = 24
ATTEMPTS = 12
GPU_PACKAGES = {"mujoco": "4.1.0", "mujoco-warp": "4.1.0", "warp-lang": "1.20.1"}


def check_gpu_versions():
    installed = {name: version(name) for name in GPU_PACKAGES}
    if installed != GPU_PACKAGES:
        raise RuntimeError(f"Expected {GPU_PACKAGES}, found {installed}")


def load(source):
    document = ET.parse(source).getroot()
    document.find("compiler").attrib.pop("meshdir", None)
    document.find("option").set("timestep", "0.005")
    for body in document.findall(".//worldbody//body"):
        for geom in body.findall("geom"):
            if geom.get("class") == "visual":
                assert body.find("inertial") is not None or geom.get("density") in ("0", None)
                body.remove(geom)
    used = {geom.get("mesh") for geom in document.findall(".//worldbody//geom")}
    asset = document.find("asset")
    for mesh in list(asset.findall("mesh")):
        if mesh.get("name") not in used:
            asset.remove(mesh)
            continue
        file = source.parent / "meshes" / "collision_089" / Path(mesh.attrib["file"]).name
        mesh.set("file", str(file))
    model = mujoco.MjModel.from_xml_string(ET.tostring(document, encoding="unicode"))
    assert (model.nq, model.nv, model.neq) == (68, 61, 6)
    return model


def start_state(model, scene):
    state = mujoco.MjData(model)
    mujoco.mj_forward(model, state)
    if scene == "free":
        model.opt.disableflags |= int(mujoco.mjtDisableBit.mjDSBL_CONTACT)
        return state
    floor = model.geom("floor").id
    for _ in range(100):
        if any(floor in contact.geom for contact in state.contact):
            return state
        mujoco.mj_step(model, state)
    raise RuntimeError("Vendor model did not reach the floor")


def self_contact_state(model):
    """Reproduce the sampled arm pose with capsule–mesh and mesh–mesh contact."""
    state = start_state(model, "collision")
    joints = [j for j in range(model.njnt) if model.jnt_limited[j] and any(
        part in model.joint(j).name.lower() for part in ("shoulder", "elbow", "wrist", "waist")
    )]
    if len(joints) != 19:
        raise RuntimeError("Expected the pinned SONIC 089 upper body joint layout")
    limits = model.jnt_range[joints]
    poses = np.random.default_rng(179).uniform(limits[:, 0], limits[:, 1], (23, len(joints)))
    state.qpos[model.jnt_qposadr[joints]] = poses[-1]
    return state


def cpu(model, initial):
    samples = []
    state = mujoco.MjData(model)
    for _ in range(ATTEMPTS):
        mujoco.mj_resetData(model, state)
        state.qpos[:] = initial.qpos
        state.qvel[:] = initial.qvel
        start = thread_time_ns()
        mujoco.mj_step(model, state, nstep=STEPS)
        samples.append((thread_time_ns() - start) / (STEPS * 1000))
    assert np.isfinite(state.qpos).all() and np.isfinite(state.qvel).all()
    return samples[2:]


def gpu_data(model, initial, worlds):
    import mujoco_warp as mjw

    model_gpu = mjw.put_model(model)
    if model.opt.disableflags & int(mujoco.mjtDisableBit.mjDSBL_CONTACT):
        model_gpu.opt.run_collision_detection = False
    return model_gpu, mjw.put_data(model, initial, nworld=worlds, nconmax=96, njmax=448)


def gpu(model, initial, worlds=1):
    import mujoco_warp as mjw
    import warp as wp

    check_gpu_versions()
    with wp.ScopedDevice("cuda:0"):
        model_gpu, data = gpu_data(model, initial, worlds)
        position, velocity = wp.clone(data.qpos), wp.clone(data.qvel)
        with wp.ScopedCapture() as capture:
            for _ in range(STEPS):
                mjw.step(model_gpu, data)
        samples = []
        for _ in range(ATTEMPTS):
            wp.copy(data.qpos, position)
            wp.copy(data.qvel, velocity)
            data.qacc.zero_()
            data.qacc_warmstart.zero_()
            data.time.zero_()
            start, end = wp.Event(enable_timing=True), wp.Event(enable_timing=True)
            wp.record_event(start)
            wp.capture_launch(capture.graph)
            wp.record_event(end)
            wp.synchronize()
            samples.append(wp.get_event_elapsed_time(start, end) * 1000 / STEPS)
        assert np.isfinite(data.qpos.numpy()).all() and np.isfinite(data.qvel.numpy()).all()
    return samples[2:]


def gpu_repeatability(model, initial, worlds, mode):
    import mujoco_warp as mjw
    from mujoco_warp._src.types import DeterminismType
    import warp as wp

    check_gpu_versions()
    flags = {
        "default": DeterminismType.NONE,
        "ordered": DeterminismType.CONTACTS | DeterminismType.CONSTRAINT,
        "full": DeterminismType.ALL,
    }[mode]
    with wp.ScopedDevice("cuda:0"):
        engine, first = gpu_data(model, initial, worlds)
        _, second = gpu_data(model, initial, worlds)
        engine.opt.deterministic = flags
        graphs = []
        for state in (first, second):
            with wp.ScopedCapture() as capture:
                mjw.step(engine, state)
            graphs.append(capture.graph)
        rng = np.random.default_rng(157)
        trajectory = []
        for step in range(STEPS):
            if step % 4 == 0:
                action = wp.array(rng.uniform(-1, 1, first.ctrl.shape).astype(np.float32))
                wp.copy(first.ctrl, action)
                wp.copy(second.ctrl, action)
            for graph in graphs:
                wp.capture_launch(graph)
            trajectory.append(dict(step=step + 1, differences=compare_stock_fields(first, second)))
    return dict(worlds=worlds, determinism=int(flags), action_seed=157, trajectory=trajectory)


def compare_stock_fields(first, second):
    result = {}
    for field in ("nacon", "nefc", "solver_niter", "qacc", "qpos", "qvel"):
        a = getattr(first, field).numpy()
        b = getattr(second, field).numpy()
        different = a.view(np.uint32) != b.view(np.uint32)
        if different.any():
            result[field] = dict(count=int(different.sum()),
                                 max_abs_difference=float(np.max(np.abs(a.astype(np.float64) - b))))
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("scene", choices=("free", "collision"))
    parser.add_argument("backend", choices=("cpu", "gpu"))
    parser.add_argument("--worlds", type=int, default=1)
    parser.add_argument("--self-contact", action="store_true", help="Start from the pinned upper body contact pose")
    parser.add_argument("--repeatability", choices=("default", "ordered", "full"),
                        help="Compare two stock GPU rollouts with identical seeded inputs")
    args = parser.parse_args()
    if args.worlds < 1 or (args.backend == "cpu" and args.worlds != 1):
        parser.error("--worlds must be positive and CPU supports only one world")
    if args.repeatability and args.backend != "gpu":
        parser.error("--repeatability requires the GPU backend")
    if args.self_contact and args.scene != "collision":
        parser.error("--self-contact requires the collision scene")
    assert version("mujoco") == "4.1.0"
    model = load(args.xml.resolve())
    state = self_contact_state(model) if args.self_contact else start_state(model, args.scene)
    if args.repeatability:
        print(json.dumps(gpu_repeatability(model, state, args.worlds, args.repeatability)))
        return
    samples = gpu(model, state, args.worlds) if args.backend == "gpu" else cpu(model, state)
    print(json.dumps({"steps": STEPS, "worlds": args.worlds, "samples_us": samples}))


if __name__ == "__main__":
    main()
