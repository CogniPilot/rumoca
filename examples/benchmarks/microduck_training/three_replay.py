"""Serve a local Three.js replay from MicroDuck rollout archives."""

import argparse
from functools import lru_cache
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
from shutil import copyfileobj
from urllib.parse import urlsplit

import mujoco
from mjviser.conversions import mujoco_mesh_to_trimesh
import numpy as np
import trimesh

from crowd_view import PART_COLORS, part_hull
from rollout_display import counters, read_layout, view_title


APP = Path(__file__).with_name("three_replay")


def body_name(model, body):
    return model.body(body).name.rsplit("/", 1)[-1]


def make_rig(scene_file):
    model = mujoco.MjModel.from_binary_path(str(scene_file))
    bodies = [i for i in range(1, model.nbody) if model.body_jntnum[i]]
    roots = [i for i in bodies if model.body_parentid[i] == 0]
    if len(roots) != 1:
        raise ValueError("The viewer needs one articulated MicroDuck per environment")
    overview = []
    detail = trimesh.Scene()
    for index, body in enumerate(bodies):
        name = body_name(model, body)
        if name in PART_COLORS:
            proxy = part_hull(model, body)
            overview.append({
                "body": index, "vertices": proxy.vertices.tolist(),
                "faces": proxy.faces.tolist(), "color": PART_COLORS[name],
            })
        node = f"body_{index}"
        detail.graph.update(frame_to=node, frame_from="world", matrix=np.eye(4))
        for geom in np.flatnonzero(model.geom_bodyid == body):
            if model.geom_group[geom] != 2 or model.geom_type[geom] != mujoco.mjtGeom.mjGEOM_MESH:
                continue
            transform = np.eye(4)
            rotation = np.empty(9)
            mujoco.mju_quat2Mat(rotation, model.geom_quat[geom])
            transform[:3, :3] = rotation.reshape(3, 3)
            transform[:3, 3] = model.geom_pos[geom]
            detail.add_geometry(
                mujoco_mesh_to_trimesh(model, geom), node_name=f"geom_{geom}",
                parent_node_name=node, transform=transform,
            )
    return model, bodies, {
        "bodyCount": len(bodies), "root": bodies.index(roots[0]), "parts": overview,
    }, detail.export(file_type="glb")


def read_entries(directory):
    with (directory / "index.jsonl").open() as source:
        return [json.loads(line) for line in source if line.endswith("\n")]


def summaries(entries, layout):
    result = []
    stride = layout.get("all_pose_stride") or 1
    for entry in entries:
        elapsed, rate = counters(layout, entry)
        result.append({
            "update": entry["iteration"] + 1, "elapsed": elapsed, "rate": rate,
            "frames": (entry["frames"] + stride - 1) // stride,
        })
    return result


def transforms(model, bodies, positions):
    data = mujoco.MjData(model)
    result = np.empty((*positions.shape[:2], len(bodies), 7), dtype="<f4")
    for frame_index, frame in enumerate(positions):
        for world, qpos in enumerate(frame):
            data.qpos[:] = qpos
            mujoco.mj_kinematics(model, data)
            result[frame_index, world, :, :3] = data.xpos[bodies]
            result[frame_index, world, :, 3:] = data.xquat[bodies]
    return result.tobytes()


def serve(rollouts, three, port):
    layouts = [read_layout(path) for path in rollouts]
    model, bodies, rig, full_mesh = make_rig(rollouts[0] / "scene.mjb")
    if len(rollouts) > 1 and (rollouts[0] / "scene.mjb").read_bytes() != (
        rollouts[1] / "scene.mjb"
    ).read_bytes():
        raise ValueError("The comparison needs the same Pollen scene and position layout")

    @lru_cache(maxsize=8)
    def chunk(run, index):
        directory, layout = rollouts[run], layouts[run]
        entry = read_entries(directory)[index]
        full = bool(layout.get("all_pose_stride"))
        with (directory / ("all-poses.npy" if full else "frames.npy")).open("rb") as source:
            source.seek(entry["all_pose_offset" if full else "offset"])
            clip = np.load(source, allow_pickle=False)[:, :, :model.nq]
        return transforms(model, bodies, clip)

    class Handler(BaseHTTPRequestHandler):
        def send_bytes(self, body, content_type):
            self.send_response(200)
            self.send_header("Content-Type", content_type)
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)

        def send_file(self, file, content_type):
            with file.open("rb") as source:
                self.send_response(200)
                self.send_header("Content-Type", content_type)
                self.send_header("Content-Length", str(file.stat().st_size))
                self.end_headers()
                copyfileobj(source, self.wfile)

        def send_json(self, data):
            self.send_bytes(json.dumps(data, allow_nan=False).encode(), "application/json")

        def do_GET(self):
            path = urlsplit(self.path).path
            try:
                if path == "/":
                    self.send_file(APP / "index.html", "text/html; charset=utf-8")
                elif path == "/replay.js":
                    self.send_file(APP / "replay.js", "text/javascript")
                elif path == "/style.css":
                    self.send_file(APP / "style.css", "text/css")
                elif path.startswith("/three/"):
                    file = (three / path.removeprefix("/three/")).resolve()
                    if not file.is_relative_to(three) or file.suffix != ".js":
                        raise ValueError("Invalid Three.js path")
                    self.send_file(file, "text/javascript")
                elif path == "/rig.json":
                    self.send_json(rig)
                elif path == "/pollen.glb":
                    self.send_bytes(full_mesh, "model/gltf-binary")
                elif path == "/runs.json":
                    self.send_json([
                        {
                            "title": view_title(layout),
                            "worlds": layout["environments"] if layout.get("all_pose_stride") else len(layout["worlds"]),
                            "environments": layout.get("environments", len(layout["worlds"])),
                            "sampleSeconds": layout["seconds_per_frame"] * (layout.get("all_pose_stride") or 1),
                            "entries": summaries(read_entries(directory), layout),
                        }
                        for directory, layout in zip(rollouts, layouts, strict=True)
                    ])
                elif path.startswith("/chunk/"):
                    _, _, run, index = path.split("/")
                    if not run.isdecimal() or not index.isdecimal():
                        raise ValueError("Invalid rollout index")
                    self.send_bytes(chunk(int(run), int(index)), "application/octet-stream")
                else:
                    self.send_error(404)
            except (IndexError, OSError, ValueError):
                self.send_error(404)

    print(f"Three.js replay at http://127.0.0.1:{port}/", flush=True)
    ThreadingHTTPServer(("127.0.0.1", port), Handler).serve_forever()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("rollout", type=Path)
    parser.add_argument("--compare", type=Path, help="show a second recorded run beside the first")
    parser.add_argument("--three-root", type=Path, default=Path("packages/rumoca-web/node_modules/three"))
    parser.add_argument("--port", type=int, default=8090)
    args = parser.parse_args()
    three = args.three_root.resolve()
    if not (three / "build" / "three.module.js").is_file():
        parser.error("install the pinned packages/rumoca-web dependencies or pass --three-root")
    serve([args.rollout, args.compare] if args.compare else [args.rollout], three, args.port)


if __name__ == "__main__":
    main()
