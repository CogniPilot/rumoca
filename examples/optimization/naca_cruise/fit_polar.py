"""Regenerate the fixed-mission response surface used in NacaCruiseDesign.mo.

Requires neuralfoil==0.3.2, numpy and AeroSandbox. Run from this directory.
"""
from itertools import product
from pathlib import Path

import numpy as np
from aerosandbox.geometry.airfoil.airfoil_families import get_NACA_coordinates
from neuralfoil import get_aero_from_coordinates

CENTER = np.array([0.025, 0.425, 0.135])
RADIUS = np.array([0.015, 0.125, 0.025])
MASS, AREA, CHORD, RHO, MU = 600, 12, 1.2, 1.225, 1.81e-5
CRUISE, APPROACH = 36, 27
CL = MASS * 9.81 / (0.5 * RHO * CRUISE**2 * AREA)
POWERS = sorted((e for e in product(range(5), repeat=3) if sum(e) <= 4), key=sum)


def reference(z):
    m, p, t = CENTER + RADIUS * z
    coords = get_NACA_coordinates(max_camber=m, camber_loc=p, thickness=t)
    angles = np.arange(-4., 8.01, 0.25)
    speeds = np.r_[np.full(len(angles), CRUISE), APPROACH]
    aero = get_aero_from_coordinates(coords, np.r_[angles, 9.], RHO * CHORD * speeds / MU,
                                     n_crit=7., model_size="large")
    lift = aero["CL"][:-1]
    assert np.all(np.diff(lift) > 0) and lift[0] < CL < lift[-1]
    return [1e4 * np.interp(CL, lift, aero["CD"][:-1]),
            np.interp(CL, lift, aero["CM"][:-1]), aero["CL"][-1], np.interp(CL, lift, angles)]


def features(z):
    return np.prod(np.power(np.asarray(z)[:, None, :], POWERS), axis=2)


def modelica_vector(x):
    return "{" + ", ".join(f"{v:.10g}" for v in x) + "}"


def main():
    grid = np.array(list(product(np.linspace(-1., 1., 6), repeat=3)))
    fit = np.linalg.lstsq(features(grid), [reference(z) for z in grid], rcond=None)[0].T
    holdout = np.random.default_rng(2412).uniform(-1., 1., (96, 3))
    errors = np.abs(features(holdout) @ fit.T - [reference(z) for z in holdout])
    print("Maximum holdout error (drag counts, Cm, approach Cl, cruise degrees):", errors.max(axis=0))
    parent, axis = [1], [1]
    for powers in POWERS[1:]:
        k = next(i for i, exponent in enumerate(powers) if exponent)
        prev = list(powers)
        prev[k] -= 1
        parent.append(1 + POWERS.index(tuple(prev)))
        axis.append(k + 1)
    lines = [f"  constant Integer n = {len(POWERS)};",
             f"  constant Integer parent[n] = {modelica_vector(parent)};",
             f"  constant Integer axis[n] = {modelica_vector(axis)};"]
    for name, row in zip(["dragCounts", "moment", "approachLift", "incidence"], fit):
        lines.append(f"  constant Real {name}[n] = {modelica_vector(row)};")
    path = Path(__file__).with_name("NacaCruiseDesign.mo")
    before, rest = path.read_text().split("  // BEGIN fitted polar\n")
    _, after = rest.split("  // END fitted polar")
    path.write_text(before + "  // BEGIN fitted polar\n" + "\n".join(lines) + "\n  // END fitted polar" + after)


if __name__ == "__main__":
    main()
