"""Fit separate main and jib deformation bases using only the training passages."""

from dataclasses import dataclass

import numpy as np

from passages import plant

# Pivots used by Rig.mo. Transform back with the same pivots after decoding.
PIVOTS = np.array([[.381, 0, .97], [2.174, 0, .93]], dtype="f")
SAILS = (slice(None, 40), slice(40, None))


def points(states, sail, local=True):
    xyz = plant(states, "rigContactVertices", 64, 3)[..., SAILS[sail], :]
    if local:
        r = plant(states, "sheetRotation", 2, 3, 3)[..., sail, :, :]
        xyz = (xyz - PIVOTS[sail]) @ r
    return xyz.reshape(*xyz.shape[:-2], -1)


@dataclass
class Basis:
    mean: np.ndarray
    vectors: np.ndarray
    sigma: np.ndarray

    @classmethod
    def fit(cls, samples, modes):
        x = samples.reshape(-1, samples.shape[-1]).astype("d")
        mean = x.mean(axis=0)
        x -= mean
        variance, axes = np.linalg.eigh((x.T @ x) / len(x))
        variance, axes = variance[::-1][:modes], axes[:, ::-1][:, :modes]
        # Disambiguate sign flips across LAPACK builds.
        polarity = np.sign(axes[np.argmax(abs(axes), axis=0), np.arange(modes)])
        sigma = np.maximum(np.sqrt(np.maximum(variance, 0)), .001)
        return cls(mean.astype("f"), (axes * polarity).astype("f"), sigma.astype("f"))

    def encode(self, x):
        return ((x - self.mean) @ self.vectors) / self.sigma

    def decode(self, coefficients):
        return (coefficients * self.sigma) @ self.vectors.T + self.mean


def fit(states, ranks):
    return [Basis.fit(points(states, i), n) for i, n in enumerate(ranks)]


def errors(estimate, truth):
    d = np.linalg.norm((estimate - truth).reshape(-1, 3), axis=-1)
    return {"rms_cm": float(100 * np.sqrt(np.mean(d ** 2))),
            "p95_cm": float(100 * np.quantile(d, .95))}


def compare(training, validation, ranks=(4, 8, 12, 16, 24, 32)):
    for i, name in enumerate(("main", "jib")):
        for local in (False, True):
            data = points(training, i, local)
            target = points(validation, i, local)
            for k in ranks:
                basis = Basis.fit(data, k)
                metric = errors(basis.decode(basis.encode(target)), target)
                print(name, "local" if local else "body", k,
                      "RMS %.2f cm p95 %.2f cm" % (metric["rms_cm"], metric["p95_cm"]))


if __name__ == "__main__":
    from pathlib import Path
    import sys
    from passages import load
    paths = [Path(p) for p in sys.argv[1:]]
    compare(load(paths, "train").states, load(paths, "validation").states)
