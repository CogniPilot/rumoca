"""Record the benchmark website in a private virtual display at wall-clock speed."""

import argparse
import json
import os
from pathlib import Path
import select
import signal
import struct
import subprocess
import tempfile
import time
from urllib.parse import urlparse


def read_frame(framebuffer):
    frame = framebuffer.read_bytes()
    if len(frame) < 100:
        return None
    header = struct.unpack_from(">25I", frame)
    expected_size = header[0] + 12 * header[19] + header[5] * header[12]
    return frame if header[1] == 7 and expected_size == len(frame) else None


def record(framebuffer, output, fps, seconds):
    command = [
        "ffmpeg", "-nostdin", "-loglevel", "warning", "-f", "image2pipe",
        "-framerate", str(fps), "-c:v", "xwd", "-i", "-", "-an",
        "-c:v", "libx264", "-preset", "veryfast", "-crf", "23", "-threads", "1",
        "-pix_fmt", "yuv420p", str(output),
    ]
    start = time.monotonic()
    start_unix_ns = time.time_ns()
    with subprocess.Popen(command, stdin=subprocess.PIPE) as encoder, output.with_suffix(".jsonl").open("w") as journal:
        assert encoder.stdin is not None
        written = 0
        latest = None
        try:
            while seconds is None or time.monotonic() - start < seconds:
                frame = read_frame(framebuffer)
                latest = frame or latest
                if latest is None:
                    time.sleep(1 / fps)
                    continue
                elapsed = time.monotonic() - start
                target = max(written + 1, int(elapsed * fps))
                for _ in range(written, target):
                    encoder.stdin.write(latest)
                written = target
                journal.write(json.dumps({
                    "recording_start_unix_ns": start_unix_ns,
                    "elapsed_seconds": elapsed,
                    "frames": written,
                    "framebuffer_read": frame is not None,
                }) + "\n")
                journal.flush()
                time.sleep(max(0.0, written / fps - (time.monotonic() - start)))
        except KeyboardInterrupt:
            pass
        finally:
            encoder.stdin.close()
    if encoder.returncode != 0:
        raise RuntimeError(f"FFmpeg exited with {encoder.returncode}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("url")
    parser.add_argument("output", type=Path)
    parser.add_argument("--fps", type=int, default=10)
    parser.add_argument("--seconds", type=float)
    parser.add_argument("--chromium", default="chromium")
    args = parser.parse_args()
    if urlparse(args.url).hostname not in {"127.0.0.1", "localhost"}:
        parser.error("the recorder accepts a local benchmark page")
    if args.output.exists() or args.fps < 1 or (args.seconds is not None and args.seconds <= 0):
        parser.error("choose a new output path and a positive frame rate and duration")

    def finish(signum, frame):
        del signum, frame
        raise KeyboardInterrupt

    signal.signal(signal.SIGTERM, finish)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="microduck-video-") as scratch:
        browser_log = args.output.with_suffix(".browser.log")
        with browser_log.open("w") as log:
            reader, writer = os.pipe()
            try:
                display_server = subprocess.Popen([
                    "Xvfb", "-displayfd", str(writer), "-screen", "0", "960x640x24",
                    "-fbdir", scratch, "-nolisten", "tcp",
                ], stdout=log, stderr=log, pass_fds=(writer,))
            finally:
                os.close(writer)
            try:
                with os.fdopen(reader, "r") as selected_display:
                    if not select.select([selected_display], [], [], 10)[0]:
                        raise TimeoutError("The private video display did not start")
                    display = selected_display.readline().strip()
                if not display.isdecimal():
                    raise RuntimeError("The private video display could not be allocated")
                browser_env = dict(os.environ, DISPLAY=f":{display}", XDG_SESSION_TYPE="x11")
                browser_env.pop("WAYLAND_DISPLAY", None)
                browser = subprocess.Popen([
                    args.chromium, "--disable-dev-shm-usage", "--disable-background-networking",
                    "--disable-sync", "--no-first-run", "--start-fullscreen", "--kiosk",
                    "--ozone-platform=x11", "--window-position=0,0", "--window-size=960,640",
                    "--use-gl=angle", "--use-angle=swiftshader", "--enable-unsafe-swiftshader",
                    f"--user-data-dir={scratch}/browser", args.url,
                ], stdout=log, stderr=log, env=browser_env)
                try:
                    time.sleep(2)
                    if browser.poll() is not None:
                        raise RuntimeError(f"The recording browser exited. See {browser_log}")
                    record(Path(scratch) / "Xvfb_screen0", args.output, args.fps, args.seconds)
                finally:
                    browser.terminate()
                    browser.wait(timeout=10)
            finally:
                display_server.terminate()
                display_server.wait(timeout=10)


if __name__ == "__main__":
    main()
