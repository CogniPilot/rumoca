"""Bind generated rigid-contact work to SONIC 089's Warp constraint launches."""

import argparse
from contextlib import contextmanager
import ctypes as ct
import json
from pathlib import Path
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import constraint
from mujoco_warp._src.types import ConeType, ConstraintType, DisableBit, IntegratorType
import numpy as np
import warp as wp
from warp._src import build, context

from cuda_replay import Kernel, dimensions, emit_cuda
from reference import STEPS, check_gpu_versions, gpu_data, load, start_state

SOURCE = Path(__file__).resolve().parent
FIXTURE = "Agibot089ContactRows"
KERNEL = "Agibot089ContactUpdate"
BLOCK = 256
PROPERTIES = ("type", "id", "pos", "margin", "D", "vel", "aref", "frictionloss")


def pick_contact_owner(metadata):
    inputs = [[], [], [], [], [], [], [], [2], [5], [], []]
    owner, = [entry for entry in metadata["owners"]
              if [arg["dimensions"] for arg in entry["inputs"]] == inputs
              and [out["value_type"]["dimensions"] for out in entry["outputs"]] == [[3]]]
    float32 = {"kind": "real", "profile": {"format": "binary32"}}
    if (
        any(arg["scalar"] != float32 for arg in owner["inputs"][:-2])
        or any(arg["scalar"]["kind"] != "boolean" for arg in owner["inputs"][-2:])
        or owner["outputs"][0]["value_type"]["scalar"] != float32
    ):
        raise RuntimeError("Unexpected checked contact-row ABI")
    return owner["id"]


def export(args):
    args.output = args.output.resolve()
    args.output.mkdir()
    path = emit_cuda(
        args, SOURCE / (FIXTURE + ".mo"), "agibot-089-contact-rows",
        {"contact.json": '{"owners": {{ typed_pure_calls.owners|tojson }}, '
                         '"workspace": {{ solve_blocks.lanes.workspace.lane_bytes }}}'},
    )
    metadata = json.loads((path / "contact.json").read_text())
    source = path / "contact_row_warp.cu"
    source.write_text(
        (path / (FIXTURE + "_ode.cu")).read_text()
        + f"\n#define RMC_CONTACT_ROW rumoca_pure_{pick_contact_owner(metadata)}\n"
        + f'#define RMC_CONTACT_WORK_BYTES {metadata["workspace"]}u\n'
        + f"#define RMC_CONTACT_PYRAMIDAL {int(ConstraintType.CONTACT_PYRAMIDAL)}\n"
        + f"#define RMC_CONTACT_FRICTIONLESS {int(ConstraintType.CONTACT_FRICTIONLESS)}\n"
        + (SOURCE / "contact_row_warp.cu").read_text(),
    )
    cubin = source.with_suffix(".cubin")
    build.build_cuda(str(source), 86, str(cubin), pch_dir=context.runtime.get_nvrtc_pch_dir(), fuse_fp=False)
    return cubin


class ContactRowStage:
    def __init__(self, model, data, cubin, report):
        if (model.opt.cone != ConeType.PYRAMIDAL or model.opt.integrator != IntegratorType.EULER
                or model.flg_adhesion or not model.is_sparse or model.nflex or model.nv != 61):
            raise RuntimeError("Expected rigid pyramidal contacts for the SONIC 089 Euler fixture")
        reference, = [node for node in report["kernel_launches"] if node["kernel"].startswith("_efc_contact_update__")]
        if reference["blockX"] != BLOCK:
            raise RuntimeError("Unexpected Warp contact row block size")
        self.reference = reference
        self.recorded_worlds = report["worlds"]
        self.kernel = Kernel(cubin, KERNEL)
        self.worlds = data.nworld
        self.workspace_stride = json.loads(cubin.with_name("contact.json").read_text())["workspace"]
        self.status = wp.zeros(data.nworld, dtype=wp.int32)
        self.actual = constraint._efc_contact_update(ConeType.PYRAMIDAL, False, False)
        self.stride = constraint.efc_threads_per_world(
            data.nworld, data.njmax, data.qvel.device, self.actual, num_waves=1,
        )
        self.workspace = wp.empty(data.nworld * self.stride * self.workspace_stride, dtype=wp.uint8)

    def launch(self, inputs, outputs, dim):
        worlds, stride = dim
        if worlds != self.worlds or stride != self.stride or stride != inputs[21]:
            raise RuntimeError("Unexpected constraint launch domain")
        blocks = (worlds * stride + BLOCK - 1) // BLOCK
        if worlds == self.recorded_worlds and blocks != self.reference["gridX"]:
            raise RuntimeError("Contact row launch differs from Warp at the recorded batch size")
        step, ratio, weights, geom_body = (inputs[i] for i in (0, 2, 3, 4))
        values = [ct.c_uint64(a.ptr) for a in (step, ratio, weights, geom_body)]
        values += [ct.c_int(s) for s in (step.shape[0], ratio.shape[0], weights.shape[0], weights.shape[1])]
        values += [ct.c_bool(not (int(inputs[1]) & DisableBit.REFSAFE))]
        values += [ct.c_uint64(inputs[i].ptr) for i in (5, 6, 7, 8, 10, 12, 13, 14, 15, 16, 17, 19)]
        values += [ct.c_int(stride), ct.c_int(inputs[11])]
        values += [ct.c_uint64(a.ptr) for a in outputs]
        values += [ct.c_uint64(self.status.ptr), ct.c_uint64(self.workspace.ptr), ct.c_uint(worlds)]
        self.kernel.launch(dimensions(blocks, BLOCK), values)

    @contextmanager
    def replace(self):
        original = wp.launch

        def dispatch(kernel, *args, **kwargs):
            if kernel is not self.actual:
                return original(kernel, *args, **kwargs)
            self.launch(kwargs["inputs"], kwargs["outputs"], kwargs["dim"])
            return None

        with patch.object(wp, "launch", dispatch):
            yield

    def close(self):
        wp.synchronize()
        self.kernel.close()


def verify(cubin, report, model, worlds):
    engine, data = gpu_data(model, start_state(model, "collision"), worlds)
    stage = ContactRowStage(engine, data, cubin, report)
    original = wp.launch
    total_rows = 0
    calls = 0
    rng = np.random.default_rng(157)

    def dispatch(kernel, *args, **kwargs):
        nonlocal calls, total_rows
        if kernel is not stage.actual:
            return original(kernel, *args, **kwargs)
        inputs, outputs = kwargs["inputs"], kwargs["outputs"]
        candidate = [wp.clone(output) for output in outputs]
        stage.launch(inputs, candidate, kwargs["dim"])
        reference = original(kernel, *args, **kwargs)
        np.testing.assert_array_equal(stage.status.numpy(), 0)
        first = sum(inputs[i].numpy() for i in (5, 6, 7))
        last = inputs[8].numpy()
        rows = np.arange(data.njmax)
        active = (rows[None, :] >= first[:, None]) & (rows[None, :] < last[:, None]) & (outputs[1].numpy() >= 0)
        for label, a, b in zip(PROPERTIES, candidate, outputs, strict=True):
            np.testing.assert_array_equal(a.numpy()[active].view(np.uint32), b.numpy()[active].view(np.uint32),
                                          err_msg=label)
        calls += 1
        total_rows += int(np.count_nonzero(active))
        return reference

    try:
        with patch.object(wp, "launch", dispatch):
            for step in range(STEPS):
                if step % 4 == 0:
                    controls = rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)
                    wp.copy(data.ctrl, wp.array(controls))
                mjw.step(engine, data)
        if calls != STEPS or total_rows == 0:
            raise RuntimeError("The rollout did not exercise the contact row update")
        return dict(worlds=worlds, steps=STEPS, active_contact_rows=total_rows, fields=list(PROPERTIES),
                    bit_exact_values=total_rows * len(PROPERTIES), **stage.kernel.resources())
    finally:
        stage.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--cubin", type=Path)
    parser.add_argument("--worlds", type=int)
    args = parser.parse_args()
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    worlds = report["worlds"] if args.worlds is None else args.worlds
    if worlds <= 0 or report["fixture"]["cuda_sm"] != 86:
        parser.error("Expected a positive batch size and the pinned sm86 report")
    with wp.ScopedDevice("cuda:0"):
        cubin = args.cubin if args.cubin is not None else export(args)
        print(json.dumps(verify(cubin, report, load(args.xml.resolve()), worlds)), flush=True)


if __name__ == "__main__":
    main()
