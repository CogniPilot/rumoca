"""Build street-tree silhouettes and small alpha-cut clusters from a leaf atlas."""

import math

import numpy as np


def branch(scene, start, end, radius, tip_radius, sides=6):
    axis = end - start
    side = np.cross(axis, (0, 0, 1))
    side /= np.linalg.norm(side)
    forward = np.cross(side, axis)
    forward /= np.linalg.norm(forward)
    ring = [math.cos(a) * side + math.sin(a) * forward
            for a in np.linspace(0, math.tau, sides, endpoint=False)]
    repeats = np.linalg.norm(axis) / 1.2
    for i, current in enumerate(ring):
        next_point = ring[(i + 1) % sides]
        coordinates = [start + radius * current, end + tip_radius * current,
                       end + tip_radius * next_point, start + radius * next_point]
        u0, u1 = i / sides, (i + 1) / sides
        scene.quad("Tree bark", coordinates, [(u0, repeats), (u0, 0), (u1, 0), (u1, repeats)])


def leaf_cluster(scene, center, width, length, yaw, pitch, flip):
    across = np.array([math.cos(yaw), 0, math.sin(yaw)]) * width / 2
    up = np.array([-math.sin(yaw) * math.sin(pitch), math.cos(pitch),
                   math.cos(yaw) * math.sin(pitch)]) * length / 2
    scene.quad("Leaves", [center - across + up, center + across + up,
                         center + across - up, center - across - up],
               [(flip, 0), (1 - flip, 0), (1 - flip, 1), (flip, 1)])


def model_tree(scene, seed):
    rng = np.random.default_rng(seed)
    root = np.array([0., -.035, 0.])
    height = rng.uniform(4.9, 7.2)
    crown = rng.uniform(1.35, 2.05)
    first = root + [rng.uniform(-.10, .10), height * .46, rng.uniform(-.10, .10)]
    top = first + [rng.uniform(-.21, .21), height * .54, rng.uniform(-.21, .21)]
    branch(scene, root, first, .15, .09)
    branch(scene, first, top, .09, .013)

    azimuth = rng.uniform(0, math.tau)
    for limb in range(7):
        angle = azimuth + limb * 2.4
        horizontal = np.array([math.cos(angle), 0, math.sin(angle)])
        reach = crown * rng.uniform(.52, 1.0)
        start = first + (top - first) * (.07 + .105 * limb)
        elbow = start + reach * .57 * horizontal + np.array([0, height * .11, 0])
        tip = elbow + reach * .43 * horizontal + np.array([0, height * .13, 0])
        branch(scene, start, elbow, .051 - limb * .004, .027, sides=5)
        branch(scene, elbow, tip, .027, .006, sides=5)
        for leaf in range(8):
            cluster = tip + rng.normal(0, crown * .29, 3)
            leaf_cluster(scene, cluster, rng.uniform(.84, 1.45), rng.uniform(.77, 1.55),
                         rng.uniform(0, math.tau), rng.uniform(-1.15, 1.15), leaf % 2)
    for leaf in range(10):
        cluster = top + rng.normal(0, crown * .37, 3)
        leaf_cluster(scene, cluster, rng.uniform(.97, 1.55), rng.uniform(.85, 1.5),
                     rng.uniform(0, math.tau), rng.uniform(-1.15, 1.15), leaf % 2)
