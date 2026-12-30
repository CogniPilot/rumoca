"""Encode Defender sound effects and synthesize the rolling tire loop."""

from array import array
import math
from pathlib import Path
import random
import subprocess
import sys
import wave

SAMPLE_RATE = 24000
DURATION = 2


def write_loop(directory, name, samples):
    pcm = array("h", (round(sample * 32767) for sample in samples))
    if sys.byteorder != "little":
        pcm.byteswap()
    with wave.open(str(directory / name), "wb") as output:
        output.setparams((1, 2, SAMPLE_RATE, 0, "NONE", "not compressed"))
        output.writeframes(pcm.tobytes())


def opus(source, destination, filters):
    subprocess.run([
        "ffmpeg", "-nostdin", "-loglevel", "error", "-y", "-i", str(source),
        "-ac", "1", "-ar", "48000", "-af", filters, "-c:a", "libopus",
        "-application", "audio", "-b:a", "64k", "-map_metadata", "-1", str(destination),
    ], check=True)


def tires():
    randomizer = random.Random(8393)
    low = 0
    samples = []
    for i in range(SAMPLE_RATE * DURATION + 480):
        noise = randomizer.uniform(-1, 1)
        low += .075 * (noise - low)
        time = i / SAMPLE_RATE
        grain = .64 + .22 * math.sin(math.tau * 24 * time) + .14 * math.sin(math.tau * 37 * time)
        samples.append((.83 * low + .18 * noise) * grain)
    for i in range(480):
        weight = i / 480
        samples[i] = samples[-480 + i] * (1 - weight) + samples[i] * weight
    return samples[:-480]


def main():
    source = Path(__file__).resolve().parents[5] / "modelica/packs/RumPakStd/Entities/Defender110/Resources/Source"
    destination = source.parent / "Audio"
    destination.mkdir(exist_ok=True)
    engine = source / "engine-loop-1.wav"
    opus(engine, destination / "engine-loop.opus", "highpass=f=25,volume=12dB")
    opus(engine, destination / "engine-start.opus",
         "atrim=start=1:end=1.195,asetpts=PTS-STARTPTS,highpass=f=35,asetrate=30720,"
         "volume=14dB,afade=d=0.065,afade=t=out:st=0.36:d=0.24")
    opus(source / "tires_squal_loop.wav", destination / "tire-skid.opus",
         "highpass=f=90,volume=-5dB")
    opus(source / "door_closing.wav", destination / "suspension-impact.opus",
         "highpass=f=55,lowpass=f=2200,volume=-3dB")
    write_loop(destination, "tire-roll.wav", tires())


if __name__ == "__main__":
    main()
