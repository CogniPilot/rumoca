"""Import matching PyTorch networks into one MAT v4 inference checkpoint."""

import argparse
from pathlib import Path

import numpy as np
import torch
from scipy.io import savemat

from columns import STEP
from dynamics import Dynamics
from readout import Decoder


def array(name, value):
    """Use columns for vectors and preserve the published nine-digit coefficients."""
    a = np.asarray(value.detach().numpy() if torch.is_tensor(value) else value, dtype=float)
    if a.ndim not in (1, 2) or not a.size:
        raise ValueError("Expected a nonempty vector or matrix for " + name)
    if not np.isfinite(a).all():
        raise ValueError("Nonfinite weight in " + name)
    return name, np.char.mod("%.9g", a).astype(np.float64)


def layers(name, weights):
    for k, layer in (("a", "A"), ("b", "B"), ("out", "C")):
        yield array(name + layer, weights[k + ".weight"])
        yield array(name + "Bias" + layer, weights[k + ".bias"])


def matrices(motion, appearance):
    if motion["teacher"] != appearance["teacher"]:
        raise ValueError("Training session mismatch")
    if motion["memory"] != 16:
        raise ValueError("The sampled Modelica interface carries 16 memory values")
    net = Dynamics(motion["width"], motion["memory"])
    net.load_state_dict(motion["model"])
    Decoder(appearance["width"], appearance["count"]).load_state_dict(appearance["model"])
    for name, value in net.named_buffers():
        yield array(name, value)
    yield from layers("motion", motion["model"])
    yield array("residual", motion["model"]["linear.weight"])
    yield from layers("panel", appearance["model"])
    yield from geometry(appearance)


def geometry(appearance):
    for name, b in zip(("main", "jib", "support"), appearance["bases"], strict=True):
        yield array(name + "Shape", b["vectors"] * b["sigma"])
        yield array(name + "Mean", b["mean"])
    yield array("loadScale", appearance["scales"])


def read(path):
    checkpoint = torch.load(path, map_location="cpu", weights_only=True)
    if checkpoint.get("dt") != STEP:
        raise ValueError(f"Expected a {STEP:g} s checkpoint in {path}")
    return checkpoint


def write(destination, entries):
    if destination.suffix != ".mat":
        raise ValueError("Choose a .mat destination for the inference checkpoint")
    savemat(destination, dict(entries), format="4", oned_as="column")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("motion", type=Path)
    parser.add_argument("appearance", type=Path)
    parser.add_argument("destination", type=Path, help="Candidate Weights.mat in a scratch library")
    args = parser.parse_args()
    motion = read(args.motion)
    write(args.destination, matrices(motion, read(args.appearance)))
    print("Teacher session SHA-256", motion["teacher"])
