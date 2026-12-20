"""Draw all recorded worlds with instanced meshes and shared camera settings."""

from itertools import product
import math

import mujoco
import numpy as np
import trimesh


PALE, AMBER, STEEL = (219, 222, 225), (252, 184, 46), (128, 140, 152)
PART_COLORS = {
    "trunk_base": PALE, "neck_pitch": STEEL, "bottom_head_shell": PALE, "jaw": AMBER,
    "upper_leg_left": STEEL, "leg_left": PALE, "ankle_left": AMBER,
    "upper_leg_right": STEEL, "leg_right": PALE, "ankle_right": AMBER,
}


def world_grid(worlds, spacing, aspect=1):
    columns = math.ceil(math.sqrt(worlds * aspect))
    rows = math.ceil(worlds / columns)
    i = np.arange(worlds)
    return np.column_stack((
        spacing * (i % columns - (columns - 1) / 2),
        spacing * (i // columns - (rows - 1) / 2),
    ))


def part_hull(model, body):
    vertices = []
    for geom in np.flatnonzero(model.geom_bodyid == body):
        if model.geom_group[geom] != 2 or model.geom_type[geom] != mujoco.mjtGeom.mjGEOM_MESH:
            continue
        mesh = model.geom_dataid[geom]
        start = model.mesh_vertadr[mesh]
        points = model.mesh_vert[start:start + model.mesh_vertnum[mesh]]
        rotation = np.empty(9)
        mujoco.mju_quat2Mat(rotation, model.geom_quat[geom])
        vertices.append(points @ rotation.reshape(3, 3).T + model.geom_pos[geom])
    if not vertices:
        raise ValueError(f"Missing a visual mesh for {model.body(body).name}")
    points = np.concatenate(vertices)
    directions = np.vstack((np.eye(3), -np.eye(3), list(product((-1, 1), repeat=3))))
    support = points[np.unique(np.argmax(points @ directions.T, axis=0))]
    return trimesh.convex.convex_hull(support)


class CrowdView:
    def __init__(self, server, model, worlds):
        parts = PART_COLORS
        body_ids = {model.body(i).name.rsplit("/", 1)[-1]: i for i in range(model.nbody)}
        missing = parts.keys() - body_ids.keys()
        if missing:
            raise ValueError(f"The all-world view needs the MicroDuck rig parts {sorted(missing)}")
        self.bodies = np.array([body_ids[name] for name in parts])
        self.model = model
        self.data = mujoco.MjData(model)
        self.offsets = world_grid(worlds, spacing=0.29, aspect=1.5)
        width, depth = np.ptp(self.offsets, axis=0) + 0.58
        span = max(width / 1.4, depth)
        self.camera_look_at = (0.12 * span, 0.0, 0.10)
        self.camera_position = (0.12 * span, -0.26 * span, 1.32 * span)
        self.positions = np.zeros((len(parts), worlds, 3), dtype=np.float32)
        self.rotations = np.zeros((len(parts), worlds, 4), dtype=np.float32)
        self.rotations[:, :, 0] = 1.0
        server.gui.configure_theme(dark_mode=True)
        server.scene.configure_default_lights(cast_shadow=False)
        floor = np.array(list(product((-width / 2, width / 2), (-depth / 2, depth / 2), (-0.012,))))
        server.scene.add_mesh_simple(
            "/Training floor", floor, np.array(((0, 2, 3), (0, 3, 1))),
            color=(28, 42, 60), cast_shadow=False, receive_shadow=False,
        )
        self.handles = []
        for i, (name, color) in enumerate(parts.items()):
            mesh = part_hull(model, self.bodies[i])
            self.handles.append(server.scene.add_batched_meshes_simple(
                f"/Ducks/{name}", mesh.vertices, mesh.faces, self.rotations[i], self.positions[i],
                batched_colors=color, cast_shadow=False, receive_shadow=False, lod="off",
            ))
        self.server = server

    def draw(self, frame, initial_xy):
        xy = self.offsets + np.clip(frame[:, :2] - initial_xy, -0.05, 0.05)
        for world, qpos in enumerate(frame):
            self.data.qpos[:] = qpos
            self.data.qpos[:2] = xy[world]
            mujoco.mj_kinematics(self.model, self.data)
            self.positions[:, world] = self.data.xpos[self.bodies]
            self.rotations[:, world] = self.data.xquat[self.bodies]
        with self.server.atomic():
            for handle, positions, rotations in zip(self.handles, self.positions, self.rotations, strict=True):
                handle.batched_positions = positions.copy()
                handle.batched_wxyzs = rotations.copy()
