"""Non-neural motion and sail predictors, fitted to the same passage split.

Compare affine and reduced quadratic regression using the neural model's
known kinematics, actuator laws, wind axes and local sail basis. No learned
network weights enter these fits. Validation is for choosing a model. Reserve
the test passages for a final comparison after choosing hyperparameters.
"""

import argparse
import json
from pathlib import Path

import torch

import cloth
from dynamics import Dynamics, advance, dataset, features
from evaluate import benchmark
from export import read
from passages import columns, load
from readout import encode
from train import mirrored


class Operator:
    """Ridge regression on wind/rig features and optional symmetric products."""

    def __init__(self, inputs, outputs, modes, ridge):
        x = inputs.double()
        self.center = x.mean(0).float()
        x -= self.center
        self.bias = outputs.double().mean(0).float()
        self.projection = None
        if modes:
            _, vectors = torch.linalg.eigh(x.T @ x)
            self.projection = vectors[:, -modes:].float().contiguous()
            self.row, self.col = torch.triu_indices(modes, modes)
        width = x.size(-1) + modes * (modes + 1) // 2
        gram = torch.zeros(width, width, dtype=torch.float64)
        rhs = torch.zeros(width, outputs.size(-1), dtype=torch.float64)
        for a, b in zip(inputs.split(4096), outputs.split(4096), strict=True):
            lifted = self.lift(a).double()
            gram.addmm_(lifted.T, lifted)
            rhs.addmm_(lifted.T, (b - self.bias).double())
        gram.diagonal().add_(ridge * len(x))
        self.weight = torch.linalg.solve(gram, rhs).float().contiguous()

    def lift(self, data):
        x = data - self.center
        if self.projection is None:
            return x
        z = (x @ self.projection).clamp(-6, 6)
        return torch.cat((x, z[..., self.row] * z[..., self.col]), -1)

    def __call__(self, data):
        return self.bias + self.lift(data) @ self.weight


def carried(state):
    return torch.cat((state[..., 3:9], state[..., 12:30]), -1)


class Motion:
    memory = 0

    def __init__(self, passages, modes, ridge):
        norm = Dynamics()
        self.scale, self.offset = norm.scale, norm.offset
        self.carry, self.delta = norm.carry, norm.delta
        self.low, self.high = norm.low, norm.high
        contact = columns(passages.states, "contact")[..., 0]
        x, u, hits = mirrored(tuple(map(torch.from_numpy, (*dataset(passages), contact))))
        keep = (hits[:, 1:] < 1) & (hits[:, :-1] < 1)
        data = features(x[:, :-1][keep], u[keep], self.scale, self.offset)
        prev = carried(x[:, :-1][keep])
        target = (carried(x[:, 1:][keep]) - self.carry * prev) / self.delta
        self.model = Operator(data, target, modes, ridge)

    def __call__(self, x, forcing, memory):
        f = features(x, forcing, self.scale, self.offset)
        learned = self.carry * carried(x) + self.delta * self.model(f)
        return advance(x, forcing, learned, self.low, self.high), memory


def fit(motion, panel, folders, modes, ridge):
    training = load(folders, "train", ids=motion["passages"])
    if training.teacher != motion["teacher"]:
        raise ValueError("Unexpected teacher for motion")
    net = Motion(training, modes, ridge)
    if motion["passages"] != panel["passages"]:
        training = load(folders, "train", ids=panel["passages"])
    if training.teacher != panel["teacher"]:
        raise ValueError("Unexpected teacher for rig")
    bases = [cloth.Basis(**{k: v.numpy() for k, v in b.items()}) for b in panel["bases"]]
    features_in, outputs, _ = encode(training, bases, augment=True)
    return net, Operator(features_in, outputs, modes, ridge)


@torch.no_grad()
def compare(args):
    motion, panel = read(args.motion), read(args.panel)
    data = load(args.data, args.split, ids=args.ids)
    if not (data.teacher == motion["teacher"] == panel["teacher"]):
        raise ValueError("Incompatible references")
    if set(motion["passages"] + panel["passages"]).intersection(data.ids):
        raise ValueError("Training leakage")
    result = {}
    for modes in args.modes:
        for ridge in args.ridge:
            net, decoder = fit(motion, panel, args.data, modes, ridge)
            score = benchmark(net, decoder, motion, panel, data)
            score["coefficients"] = [model.weight.numel() for model in (net.model, decoder)]
            result[f"{modes}/{ridge}"] = score
    return result


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("motion", type=Path)
    parser.add_argument("panel", type=Path)
    parser.add_argument("data", type=Path, nargs="+")
    parser.add_argument("--split", default="validation", choices=("validation", "test"))
    parser.add_argument("--ids", type=int, nargs="+")
    parser.add_argument("--modes", type=int, nargs="+", default=[0, 12])
    parser.add_argument("--ridge", type=float, nargs="+", default=[.001])
    settings = parser.parse_args()
    if any(x < 0 for x in settings.modes) or any(x <= 0 for x in settings.ridge):
        parser.error("Expected nonnegative modes and positive regularization")
    torch.set_num_threads(1)
    print(json.dumps(compare(settings), allow_nan=False, indent=2))
