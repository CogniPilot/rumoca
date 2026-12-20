"""Display the poses captured directly from a running MicroDuck training job."""

import argparse
from contextlib import ExitStack
import json
import math
import os
from pathlib import Path
import time

from rollout_display import counters, read_layout, view_title


def read_new_entries(stream):
    entries = []
    while True:
        position = stream.tell()
        line = stream.readline()
        if not line.endswith("\n"):
            stream.seek(position)
            return entries
        entries.append(json.loads(line))


def closeup_view(server, model, worlds):
    import mujoco
    from mjviser import ViserMujocoScene
    import numpy as np

    from crowd_view import world_grid

    data = mujoco.MjData(model)
    offsets = world_grid(worlds, spacing=0.65)
    scene = ViserMujocoScene(server, model, num_envs=worlds)
    scene.camera_tracking_enabled = False
    positions = np.empty((worlds, model.nbody, 3))
    rotations = np.empty((worlds, model.nbody, 3, 3))

    def draw(frame, initial_xy):
        xy = offsets + np.clip(frame[:, :2] - initial_xy, -0.18, 0.18)
        for world, qpos in enumerate(frame):
            data.qpos[:] = qpos
            data.qpos[:2] = xy[world]
            mujoco.mj_kinematics(model, data)
            positions[world] = data.xpos
            rotations[world] = data.xmat.reshape(-1, 3, 3)
        scene.update_from_arrays(positions, rotations)

    return draw


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("rollout", type=Path)
    parser.add_argument("--port", type=int, default=8081)
    parser.add_argument("--replay", action="store_true", help="play recorded updates in order")
    parser.add_argument("--loop", action="store_true", help="repeat the archived replay")
    parser.add_argument("--start-iteration", type=int, default=0)
    parser.add_argument("--preview-rollout", type=Path, help="warm the browser using a previous run of the same scene")
    parser.add_argument("--close-up", action="store_true", help="use detailed meshes for the sampled worlds")
    args = parser.parse_args()
    if args.loop:
        args.replay = True
    os.environ["MUJOCO_GL"] = "disable"

    import mujoco
    import numpy as np
    import viser

    preview_rollout = args.preview_rollout or args.rollout
    layout = read_layout(preview_rollout)
    scene_file = preview_rollout / "scene.mjb"
    model = mujoco.MjModel.from_binary_path(str(scene_file))
    overview = bool(layout.get("all_pose_stride")) and not args.close_up
    worlds = layout["environments"] if overview else len(layout["worlds"])
    title = view_title(layout)
    server = viser.ViserServer(host="127.0.0.1", port=args.port, label=title)
    server.scene.set_up_direction("+z")
    panel = server.gui.add_markdown(f"## {title}\nWaiting for the first rollout.")
    if overview:
        from crowd_view import CrowdView

        crowd = CrowdView(server, model, worlds)
        draw = crowd.draw
        camera_position, camera_look_at = crowd.camera_position, crowd.camera_look_at
    else:
        draw = closeup_view(server, model, worlds)
        camera_position, camera_look_at = (1.75, -2.1, 1.75), (0.0, 0.0, 0.15)

    @server.on_client_connect
    def set_camera(client):
        client.camera.position = camera_position
        client.camera.look_at = camera_look_at
        client.camera.fov = math.radians(48)

    preview = np.broadcast_to(model.qpos0, (worlds, model.nq))
    draw(preview, preview[:, :2])
    sample_seconds = layout["seconds_per_frame"] * (layout["all_pose_stride"] if overview else 1)
    stride = max(1, round(1 / ((15 if overview else 25) * sample_seconds)))
    wait_seconds = stride * sample_seconds
    latest = None
    while not (args.rollout / "layout.json").exists():
        time.sleep(0.25)
    if args.preview_rollout and (
        read_layout(args.rollout) != layout
        or (args.rollout / "scene.mjb").read_bytes() != scene_file.read_bytes()
    ):
        raise ValueError("The preview and captured rollout must use the same scene and layout")
    with ExitStack() as stack:
        index = stack.enter_context((args.rollout / "index.jsonl").open())
        filename = "all-poses.npy" if overview else "frames.npy"
        frames = stack.enter_context((args.rollout / filename).open("rb"))
        while True:
            if args.replay and not server.get_clients():
                time.sleep(0.25)
                continue
            entries = [entry for entry in read_new_entries(index) if entry["iteration"] >= args.start_iteration]
            if not entries:
                if args.loop and latest is not None:
                    index.seek(0)
                    continue
                if overview or latest is None or args.replay:
                    time.sleep(0.25)
                    continue
                entries = [latest]
            elif not args.replay:
                entries = entries[-1:]
            for entry in entries:
                latest = entry
                frames.seek(entry["all_pose_offset" if overview else "offset"])
                clip = np.load(frames, allow_pickle=False)
                elapsed, rate = counters(layout, entry)
                rate_label = f"### {rate:,.0f} env steps/s\n" if rate is not None else ""
                replay_label = " · Replay" if args.replay else ""
                panel.content = (
                    f"## {title}\n{rate_label}"
                    f"**PPO update {entry['iteration'] + 1}** · **{elapsed} elapsed**{replay_label}\n\n"
                    f"{worlds:,} of {layout.get('environments', worlds):,} environments shown"
                )
                for frame in clip[::stride]:
                    start = time.monotonic()
                    draw(frame[:, :model.nq], clip[0, :, :2])
                    time.sleep(max(0, wait_seconds - (time.monotonic() - start)))


if __name__ == "__main__":
    main()
