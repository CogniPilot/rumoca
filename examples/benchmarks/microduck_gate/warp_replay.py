'''Replay the pinned MicroDuck scenes with MuJoCo Warp.'''
from contextlib import contextmanager
import json
import re
import sys
import time
import xml.etree.ElementTree as xml
from pathlib import Path

import mujoco
import mujoco_warp as mjw
import numpy as np
import warp as wp

WORLDS = 1024
TICKS = 24

@wp.kernel
def drive(
    qpos: wp.array2d(dtype=wp.float32),
    qvel: wp.array2d(dtype=wp.float32),
    target: wp.array2d(dtype=wp.float32),
    home: wp.array(dtype=wp.float32),
    lo: wp.array(dtype=wp.float32),
    hi: wp.array(dtype=wp.float32),
    tick: int,
    applied: wp.array2d(dtype=wp.float32),
    damping: wp.array2d(dtype=wp.float32),
):
    world, joint = wp.tid()
    q = qpos[world,joint+7]
    v = qvel[world,joint+6]
    reference = wp.clamp(home[joint] + 0.5 * (hi[joint]-lo[joint])*wp.clamp(target[tick,joint], -1.0, 1.0), lo[joint], hi[joint])
    torque = wp.clamp(0.55 * (reference - q), -0.96, 0.96)
    friction = 0.0
    if joint != 9:
        friction = 0.0048 * wp.tanh(v / 0.005)
    stop = float(0.0)
    if q > hi[joint]:
        stop = -wp.max(0.0,100.0*(q-hi[joint])+0.9*v)
    elif q < lo[joint]:
        stop = wp.max(0.0,100.0*(lo[joint]-q)-0.9*v)
    damping_value = float(0.053)
    if stop != 0.0:
        damping_value += 0.9
    damping[world,joint+6] = damping_value
    applied[world,joint+6] = torque - friction + stop + (damping_value-0.053)*v

@contextmanager
def workload(scene, worlds=WORLDS, *, zero_constraints=False):
    if zero_constraints and scene != "free":
        raise ValueError("zero constraint capacity requires free motion")
    fixture = Path(__file__).with_name("fixture")
    model_name = {"free": "MuJoCoMicroDuckFree", "contact": "MuJoCoMicroDuckCollision"}[scene]
    models = fixture.parents[3] / "modelica/Rumoca/Benchmarks/MuJoCo/Examples"
    source = (models / (model_name + ".mo")).read_text()

    def vector(pattern):
        match = re.search(pattern, source)
        return np.fromstring(match[1], sep=",", dtype=np.float32)

    scene_xml = xml.parse(fixture / "free.xml").getroot()
    if scene == "contact":
        world = scene_xml.find("worldbody")
        body = world.find(".//body[@name='body6']")
        world.insert(0, xml.Element("geom", name="ground", type="plane", size="0 0 0.1"))
        xml.SubElement(body, "geom", name="ball", type="sphere", size="0.009999999776482582")
        xml.SubElement(
            xml.SubElement(scene_xml, "contact"), "pair", geom1="ground", geom2="ball",
            condim="3", friction="1 1 9.999999747378752e-06 9.999999747378752e-06 9.999999747378752e-06",
            solref="0.019999999552965164 1",
            solimp="0.8999999761581421 0.949999988079071 0.0010000000474974513 0.5 2",
            margin="0", gap="0",
        )

    model = mujoco.MjModel.from_xml_string(xml.tostring(scene_xml, encoding="unicode"))
    model.opt.solver = mujoco.mjtSolver.mjSOL_NEWTON
    ticks = TICKS
    wp.init()
    with wp.ScopedDevice("cuda:0"):
        gpu = mjw.put_model(model)
        gpu.opt.run_collision_detection = scene == "contact"
        gpu.dof_damping = wp.array(np.tile(model.dof_damping, (worlds, 1)), dtype=wp.float32)
        contacts, rows = (0, 0) if zero_constraints else (1, 8)
        data = mjw.put_data(model, mujoco.MjData(model), nworld=worlds, nconmax=contacts, njmax=rows)
        if data.njmax != rows:
            raise RuntimeError(f"requested {rows} constraint rows, got {data.njmax}")
        actions = wp.array(np.fromfile(fixture / "commands.f32", dtype="<f4").reshape(ticks, 15))
        home, lower, upper = [
            wp.array(vector(rf"parameter Real {name}\[15\] = \{{([^}}]+)}}"))
            for name in ("home", "lower", "upper")
        ]
        initial = vector(r"discrete Real position\[22\]\(start = \{([^}]+)\}")
        initial = wp.array(np.tile(initial, (worlds, 1)))

        def reset():
            wp.copy(data.qpos, initial)
            for array in (data.qvel, data.qacc, data.qacc_warmstart, data.qfrc_applied, data.time):
                array.zero_()

        def advance(tick):
            wp.launch(
                drive, dim=(worlds, 15),
                inputs=[data.qpos, data.qvel, actions, home, lower, upper, tick],
                outputs=[data.qfrc_applied, gpu.dof_damping],
            )
            mjw.step(gpu, data)

        yield model, gpu, data, reset, advance


def run(scene, trace_path, worlds=WORLDS, *, zero_constraints=False):
    ticks = TICKS
    with workload(scene, worlds, zero_constraints=zero_constraints) as (_, _, data, reset, advance):
        reset()
        trace, contacts = [], []
        for tick in range(ticks):
            advance(tick)
            trace.append(np.concatenate((data.qpos.numpy()[0], data.qvel.numpy()[0])))
            contacts.append(int(data.nacon.numpy()[0]))
        if not np.isfinite(trace).all() or bool(max(contacts)) != (scene == "contact"):
            raise RuntimeError(f"unexpected {scene} trajectory or contact counts {contacts}")
        np.asarray(trace, dtype="<f4").tofile(trace_path)

        with wp.ScopedCapture() as capture:
            for tick in range(ticks):
                advance(tick)
        warmup = time.monotonic() + 0.25
        while time.monotonic() < warmup:
            reset()
            wp.capture_launch(capture.graph)
            wp.synchronize()

        timings = []
        for _ in range(10):
            reset()
            wp.synchronize()
            start, stop = wp.Event(enable_timing=True), wp.Event(enable_timing=True)
            wp.record_event(start)
            wp.capture_launch(capture.graph)
            wp.record_event(stop)
            wp.synchronize()
            timings.append(wp.get_event_elapsed_time(start, stop) * 1000 / ticks)
        print(json.dumps({"worlds": worlds, "steps": ticks, "contacts": contacts, "timings_us": timings,
                          "njmax": data.njmax, "mujoco": mujoco.__version__,
                          "mujoco_warp": mjw.__version__, "warp": wp.__version__}))


if __name__ == "__main__":
    run(sys.argv[1], sys.argv[2], int(sys.argv[3]) if len(sys.argv) > 3 else WORLDS,
        zero_constraints=sys.argv[4:] == ["--zero-constraints"])
