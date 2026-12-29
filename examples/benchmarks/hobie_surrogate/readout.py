"""Train the mesh and instrumentation decoder independently from the motion model."""

import argparse
from pathlib import Path

import numpy as np
import torch
from torch import nn

import cloth
from columns import STEP
from dynamics import Dynamics, N_FEATURES, N_FIELD, dataset, features
from passages import columns, load, plant, series
from train import mirrored, updater


def flatten(a):
    return a.reshape(*a.shape[:2], -1)


def rig(a):
    return np.concatenate((
        flatten(plant(a, "mastStations", 8, 3)),
        flatten(plant(a, "standingPaths", 4, 3, 3)),
        plant(a, "mainGooseneck", 3),
    ), -1)


def symmetric_geometry(table):
    """Reflect local meshes and hardware, swapping the shroud attachments."""
    results = []
    for x in (cloth.points(table, 0), cloth.points(table, 1), rig(table)):
        reflected = x.copy()
        reflected[..., 1::3] *= -1
        if x.shape[-1] == 63:
            reflected[..., 24:42] = reflected[..., 24:42].reshape(
                *x.shape[:-1], 2, 9)[..., ::-1, :].reshape(*x.shape[:-1], 18)
        results.append(np.concatenate((x, reflected), 0))
    return results


def symmetric_loads(loads):
    reflected = loads.copy()
    reflected[..., :42] *= -1
    # Foils swap their hull. Vectors and axial vectors reflect differently.
    reflected[..., 42:54] = np.roll(loads[..., 42:54], 6, axis=-1)
    reflected[..., 43:60:3] *= -1
    reflected[..., 60:66] *= -1
    reflected[..., 61:66:3] *= -1
    reflected[..., 69:75] = np.roll(loads[..., 69:75], 3, axis=-1)
    reflected[..., 67:75:3] *= -1
    reflected[..., 76:78] = loads[..., 76:78][..., ::-1]
    reflected[..., 75:78] *= -1
    reflected[..., 79:81] = loads[..., 79:81][..., ::-1]
    reflected[..., 83:95] = np.roll(loads[..., 83:95], 6, axis=-1)
    return np.concatenate((loads, reflected), 0)


def targets(a, bases, augment=False):
    geometry = symmetric_geometry(a) if augment else [cloth.points(a, 0), cloth.points(a, 1), rig(a)]
    shape = np.concatenate([b.encode(x) for x, b in zip(geometry, bases, strict=True)], -1)
    # The inverse hyperbolic sine handles signed forces and the transition
    # from a slack line to a short, high tension transient.
    fields = [
        (series(a, "system.pressureJump", 42), 10),
        (plant(a, "bodyLoad", 4, 3), 25),
        (plant(a, "sailFluidForce", 2, 3), 30),
        (plant(a, "sailFluidMoment", 2, 3), 80),
        (plant(a, "sheetForce", 3, 3), 20),
        (plant(a, "sheetYaw", 3), 25),
        (columns(a, "mainLoad portJib starboardJib"), 10),
        (columns(a, "system.plant.forestayTension system.plant.jibHalyardTension"), 40),
        (plant(a, "sectionVolume", 2, 6), .01),
    ]
    loads = np.concatenate([flatten(x) for x, _ in fields], -1)
    if augment:
        loads = symmetric_loads(loads)
    scales = np.concatenate([np.full(flatten(x).shape[-1], s, dtype="f") for x, s in fields])
    return np.concatenate((shape, np.arcsinh(loads / scales)), -1), scales


def encode(data, bases, augment=False, stride=1):
    x, u = dataset(data)
    # Use the current weather and the commands that produced this snapshot.
    u = np.concatenate((u[:, 1:, :N_FIELD], u[:, :-1, N_FIELD:]), -1)
    x = torch.from_numpy(x[:, 1:-1:stride])
    u = torch.from_numpy(u[:, ::stride])
    if augment:
        x, u, _ = mirrored((x, u, x.new_empty(0)))
    truth = data.states[:, 1:-1:stride]
    label, scales = targets(truth, bases, augment)
    norm = Dynamics()
    f = features(x, u, norm.scale, norm.offset)
    return f.flatten(0, 1), torch.from_numpy(label).flatten(0, 1), scales


class Decoder(nn.Module):
    def __init__(self, width, count):
        super().__init__()
        self.a = nn.Linear(N_FEATURES, width)
        self.b = nn.Linear(width, width)
        self.out = nn.Linear(width, count)

    def forward(self, features):
        return self.out(self.b(self.a(features).tanh()).tanh())


def weights(y, bases):
    sigma = np.concatenate([b.sigma for b in bases])
    weight = torch.ones(y.size(1))
    # Keep the smaller shape modes in the regression without assigning
    # millimeter-scale deformations the same cost as a displaced clew.
    weight[:len(sigma)] = torch.from_numpy(np.clip(8 * sigma, .30, 6))
    weight[len(sigma) + 78:len(sigma) + 81] = 3
    return weight


def train(args):
    if args.stride < 1:
        raise ValueError("Decoder sampling stride must be positive")
    torch.manual_seed(args.seed)
    training, valid = [load(args.data, part) for part in ("train", "validation")]
    if training.teacher != valid.teacher:
        raise ValueError("Teacher mismatch")
    print("Passages", len(training.ids), len(valid.ids), flush=True)
    bases = [cloth.Basis.fit(points, rank)
             for points, rank in zip(symmetric_geometry(training.states[:, ::args.stride]), args.ranks, strict=True)]
    x, y, scales = encode(training, bases, augment=True, stride=args.stride)
    vx, vy, _ = encode(valid, bases)
    weight = weights(y, bases).to(args.device)
    model = Decoder(args.width, y.size(1)).to(args.device)
    x, y, vx, vy = [t.to(args.device) for t in (x, y, vx, vy)]

    def objective():
        k = torch.randint(len(x), (args.batch,), device=args.device)
        pred = model(x[k])
        return (weight * ((1 + (pred - y[k]).square()).sqrt() - 1)).mean()

    best = float("inf")
    for stage in args.schedule.split(","):
        count, rate = stage.split("/")
        step = updater(model, objective, float(rate),
                       args.device == "cuda" and not args.no_graph)
        for n in range(1, int(count) + 1):
            value = step()
            if n % 500 != 0 and n != int(count):
                continue
            with torch.no_grad():
                estimate = model(vx)
                score = float((weight * ((1 + (estimate - vy).square()).sqrt() - 1)).mean())
                delta = (estimate - vy).cpu().numpy()
            pos, cm = 0, []
            for basis in bases:
                end = pos + len(basis.sigma)
                distance = (delta[:, pos:end] * basis.sigma) @ basis.vectors.T
                cm.append(round(100 * np.sqrt((distance ** 2).mean() * 3), 2).item())
                pos = end
            print(n, "%.5f train %.5f valid" % (float(value), score), "mode error cm", cm)
            if score < best:
                best = score
                torch.save(dict(
                    dt=STEP, stride=args.stride,
                    model=model.state_dict(), width=args.width, count=y.size(1),
                    bases=[dict(mean=torch.from_numpy(b.mean), vectors=torch.from_numpy(b.vectors),
                                sigma=torch.from_numpy(b.sigma)) for b in bases],
                    scales=torch.from_numpy(scales), teacher=training.teacher,
                    passages=training.ids, validation=valid.ids, seed=args.seed,
                    schedule=args.schedule, batch=args.batch, best_stage=stage, best_step=n,
                ), args.output)
        del step


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("data", nargs="+", type=Path)
    parser.add_argument("--stride", type=int, default=2,
                        help="Sample every Nth teacher state for decoder training only")
    parser.add_argument("--seed", type=int, default=49)
    parser.add_argument("--width", type=int, default=96)
    parser.add_argument("--ranks", type=int, nargs=3, default=[24, 16, 10])
    parser.add_argument("--batch", type=int, default=1024)
    parser.add_argument("--device", default="cuda" if torch.cuda.is_available() else "cpu")
    parser.add_argument("--no-graph", action="store_true")
    parser.add_argument("--schedule", default="5000/.002,3500/.0006,2000/.0002")
    train(parser.parse_args())
