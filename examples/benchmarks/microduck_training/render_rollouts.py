"""Render an MP4 from the archived training poses and elapsed times."""

import argparse
import json
import math
import os
from pathlib import Path
import subprocess

from rollout_display import counters, read_layout, view_title


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("rollout", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--clips", type=int, default=16, help="sample this many updates from the archive")
    parser.add_argument("--total-worlds", type=int, help="environment count for an older archive")
    args = parser.parse_args()
    if args.clips < 1 or (args.total_worlds is not None and args.total_worlds < 1) or args.output.exists():
        parser.error("choose a new output path and positive clip and world counts")
    os.environ.setdefault("MUJOCO_GL", "egl")

    import mujoco
    import numpy as np
    from PIL import Image, ImageDraw, ImageFont

    layout = read_layout(args.rollout)
    if args.total_worlds is not None:
        layout.setdefault("environments", args.total_worlds)
    entries = [json.loads(line) for line in (args.rollout / "index.jsonl").read_text().splitlines()]
    if not entries:
        raise ValueError("The rollout archive has no frames")
    count = min(args.clips, len(entries))
    clips = [entries[index] for index in np.linspace(0, len(entries) - 1, count, dtype=int)]
    model = mujoco.MjModel.from_binary_path(str(args.rollout / "scene.mjb"))
    data = mujoco.MjData(model)
    worlds = len(layout["worlds"])
    total_worlds = layout.get("environments", worlds)
    title = view_title(layout)
    columns = min(worlds, 4)
    rows = math.ceil(worlds / columns)
    tile_width, tile_height = 256, 192
    width, height = columns * tile_width, rows * tile_height + 88
    model.vis.global_.offwidth = max(model.vis.global_.offwidth, tile_width)
    model.vis.global_.offheight = max(model.vis.global_.offheight, tile_height)
    camera = mujoco.MjvCamera()
    camera.type = mujoco.mjtCamera.mjCAMERA_FREE
    camera.lookat[:] = (0.0, 0.0, 0.14)
    camera.distance = 0.65
    camera.azimuth = 130
    camera.elevation = -22
    font = ImageFont.load_default(size=25)
    caption = ImageFont.load_default(size=16)
    fps = round(1 / layout["seconds_per_frame"])
    cmd = [
        "ffmpeg", "-nostdin", "-loglevel", "warning", "-f", "rawvideo", "-pix_fmt", "rgb24",
        "-s", f"{width}x{height}", "-r", str(fps), "-i", "-", "-an", "-c:v", "libx264",
        "-crf", "19", "-threads", "1", "-pix_fmt", "yuv420p", str(args.output),
    ]
    with (args.rollout / "frames.npy").open("rb") as frames, mujoco.Renderer(
        model, height=tile_height, width=tile_width,
    ) as renderer, subprocess.Popen(cmd, stdin=subprocess.PIPE) as encoder:
        assert encoder.stdin is not None
        for entry in clips:
            frames.seek(entry["offset"])
            clip = np.load(frames, allow_pickle=False)
            elapsed, rate = counters(layout, entry)
            rate_label = f"    ·    {rate:,.0f} env steps/s" if rate is not None else ""
            for frame in clip:
                canvas = Image.new("RGB", (width, height), "#14212b")
                draw = ImageDraw.Draw(canvas)
                draw.text((24, 15), title, font=font, fill="white")
                draw.text(
                    (24, 54),
                    f"PPO update {entry['iteration'] + 1}    ·    {elapsed} training elapsed"
                    f"{rate_label}    ·    {worlds} of {total_worlds:,} environments",
                    font=caption, fill="#c5dce6",
                )
                for world, values in enumerate(frame):
                    data.qpos[:] = values[:model.nq]
                    data.qvel[:] = values[model.nq:model.nq + model.nv]
                    camera.lookat[:2] = data.qpos[:2]
                    mujoco.mj_forward(model, data)
                    renderer.update_scene(data, camera=camera)
                    left = (world % columns) * tile_width
                    top = (world // columns) * tile_height + 88
                    canvas.paste(
                        Image.fromarray(renderer.render()),
                        (left, top),
                    )
                    draw.line((left, top, left + tile_width, top), fill="#14212b")
                    draw.line((left, top, left, top + tile_height), fill="#14212b")
                    draw.text(
                        (left + 12, top + 10), f"World {layout['worlds'][world]}",
                        font=caption, fill="white",
                    )
                encoder.stdin.write(canvas.tobytes())
        encoder.stdin.close()
    if encoder.returncode != 0:
        raise RuntimeError(f"FFmpeg exited with {encoder.returncode}")


if __name__ == "__main__":
    main()
