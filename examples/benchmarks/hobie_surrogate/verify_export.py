"""Verify the Modelica transition and decode against their learned reference."""

import argparse
from pathlib import Path
import time

import numpy as np
import torch
from scipy.io import loadmat

from columns import STEP
from dynamics import Dynamics, dataset, features
from export import matrices, read
from readout import Decoder
from session import serve


def check_checkpoint(path, motion, cloth):
    """Verify the entire MAT payload, including columns and inactive weights."""
    data = loadmat(path)
    expected = dict(matrices(motion, cloth))
    if data.keys() != expected.keys():
        raise ValueError(f"Unexpected checkpoint matrices: {data.keys() ^ expected.keys()}")
    for name, value in expected.items():
        np.testing.assert_array_equal(data[name], value.reshape(len(value), -1), err_msg=name)


def vector(name, n):
    return [f"{name}[{i+1}]" for i in range(n)]


def models(motion, cloth):
    a = Dynamics(motion["width"], motion["memory"])
    a.load_state_dict(motion["model"])
    b = Decoder(cloth["width"], cloth["count"])
    b.load_state_dict(cloth["model"])
    return a.eval(), b.eval()


def decode(output, cloth):
    start, parts = 0, []
    for b in cloth["bases"]:
        end = start + len(b["sigma"])
        parts.append((output[..., start:end] * b["sigma"]) @ b["vectors"].T + b["mean"])
        start = end
    parts.append(output[..., start:].clamp(-7, 7).sinh() * cloth["scales"])
    return torch.cat(parts, dim=-1)


def trace(path, teacher):
    with np.load(path, allow_pickle=False) as table:
        if str(table["teacher"]) != teacher:
            raise ValueError("Validation trace belongs to a different teacher session")
        from passages import Passages
        p = Passages([int(table["seed"])], str(table["teacher"]),
                     table["commands"][None].astype("f"), table["states"][None])
    _, f = dataset(p)
    return f[0]


@torch.no_grad()
def compare(request, motion, cloth, inputs, outputs, forces):
    a, b = models(motion, cloth)
    state = request("values", names=outputs[:47])["values"]
    for row in forces:
        x = torch.Tensor(state)
        u = torch.from_numpy(row)
        y, h = a(x[:31], u, x[31:])
        g = decode(b(features(y, u, a.scale, a.offset)), cloth)
        expected = torch.cat([y, h, g]).numpy()
        request("set_inputs", inputs=list(zip(inputs, row.tolist(), strict=True)))
        request("step", dt=STEP)
        result = request("values", names=outputs)
        got = np.array(result["values"], dtype=float)
        if not np.isfinite(got).all():
            raise ValueError("Missing output in Modelica session")
        diff = abs(expected - got) / (1 + abs(expected))
        yield result["time"], diff.max(), outputs[diff.argmax()], got[diff.argmax()], expected[diff.argmax()]
        state = got[:47]


def measure(request, inputs, outputs, forces):
    request("reset")
    start = time.perf_counter()
    for row in forces:
        request("set_inputs", inputs=list(zip(inputs, row.tolist(), strict=True)))
        request("step", dt=STEP)
        if outputs:
            request("values", names=outputs)
    elapsed = time.perf_counter() - start
    t = request("values", names=["state[1]"])["time"]
    np.testing.assert_allclose(t, len(forces) * STEP, atol=1e-7)
    print(f"{len(outputs)} outputs, {t:g} s in {elapsed:.4f} s, {t/elapsed:.2f}x")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("compiler", "session", "motion", "cloth", "trace"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--steps", type=int, default=600)
    parser.add_argument("--checkpoint", type=Path, help="Verify every matrix in Weights.mat")
    args = parser.parse_args()
    motion, cloth = read(args.motion), read(args.cloth)
    if motion["teacher"] != cloth["teacher"]:
        raise ValueError("Dynamics and sail geometry belong to different teacher sessions")
    if args.checkpoint:
        check_checkpoint(args.checkpoint, motion, cloth)
    fields = trace(args.trace, motion["teacher"])[:args.steps]
    inputs = vector("weather", 11) + vector("command", 18)
    outputs = vector("state", 47) + vector("geometry", 350)
    start = time.perf_counter()
    with serve(args.compiler, args.session) as request:
        print(f"Startup {time.perf_counter()-start:.3f} s")
        checks = list(compare(request, motion, cloth, inputs, outputs, fields))
        worst = max(checks, key=lambda x: x[1])
        print("First", checks[0], "worst", worst)
        for n in (len(outputs), 31, 0):
            measure(request, inputs, outputs[:n], fields)
        if worst[1] > .0002:
            raise AssertionError(f"Export discrepancy {worst}")


if __name__ == "__main__":
    main()
