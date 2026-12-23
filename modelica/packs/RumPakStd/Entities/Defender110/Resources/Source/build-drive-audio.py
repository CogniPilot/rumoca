"""Synthesize loopable four-cylinder engine and tire recordings for Defender 110."""

from array import array
import math
from pathlib import Path
import random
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


def engine():
    # Four combustion pulses per two crankshaft revolutions, at 1800 rpm.
    randomizer = random.Random(5811)
    for i in range(SAMPLE_RATE * DURATION):
        time = i / SAMPLE_RATE
        cycle = time * 15 % 1
        texture = randomizer.uniform(-1, 1)
        firing = 0
        for cylinder, strength in enumerate((1.0, .86, .96, .91)):
            phase = (cycle * 4 - cylinder) % 4
            firing += strength * (math.exp(-phase * 11) - .58 * math.exp(-phase * 6))
        exhaust = math.sin(math.tau * 60 * time + .17 * math.sin(math.tau * 15 * time))
        harmonics = .13 * math.sin(math.tau * 120 * time) + .08 * math.sin(math.tau * 180 * time)
        mechanical = .035 * math.sin(math.tau * 390 * time + .25 * math.sin(math.tau * 30 * time))
        envelope = 1 + .055 * math.sin(math.tau * 2 * time)
        yield envelope * (.29 * exhaust + harmonics + .62 * firing + mechanical + .045 * texture)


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
    destination = Path(__file__).resolve().parent.parent / "Audio"
    destination.mkdir(exist_ok=True)
    write_loop(destination, "engine-inline-four.wav", engine())
    write_loop(destination, "tire-roll.wav", tires())


if __name__ == "__main__":
    main()
