"""Two small RDD2 battery equations, independent of simulation or navigation."""

import math
import struct
from pathlib import Path

HERE = Path(__file__).resolve().parent
FIXTURE = HERE / "BatteryComparison/package.mo"
SOURCE = HERE.parents[3] / "modelica/packs/RumPakStd/Entities/Rdd2/Battery.mo"
WIDTH = {"current": 4, "voltage": 2}
BATCH = 256
LIMIT = 16 * 2**-23


def inputs(kernel):
    # Exactly representable in binary32, including both sides of every clamp.
    if kernel == "current":
        return [
            [0.0, 0.0, 0.0, 1.0]
            if i == 63
            else [
                (i - 32) / 16,
                (i % 17) / 16,
                -((i * 7) % 19) / 16,
                ((i * 5) % 21) / 16,
            ]
            for i in range(64)
        ]
    return [
        [
            (i - 4) / 32 if i % 3 == 1 else (i % 13 - 2) / 8,
            [-1, 0, 1, 20, 52, 300, 900, 0.5][i % 8],
        ]
        for i in range(64)
    ]


def input_stream(kernel):
    cases = inputs(kernel)
    fault = [math.nan, *cases[0][1:]]
    return b"".join(struct.pack(f"<{WIDTH[kernel]}f", *x) for x in [fault, *cases])


def oracle(kernel, x):
    if kernel == "current":
        return 0.35 + 13 * sum(min(1, abs(load)) ** 3 for load in x)
    q = min(1, max(0, x[0]))
    cell = 3.25 + 0.34 * (1 - (1 - q) ** 18) + 0.36 * q + 0.25 * q**6
    return max(0, 4 * cell - 0.028 * (1 + 0.85 * (1 - q) ** 3) * max(0, x[1]))


def check(kernel, actual):
    values = struct.unpack("<64f", actual)
    expected = [oracle(kernel, x) for x in inputs(kernel)]
    if not all(map(math.isfinite, values)):
        raise ValueError("non-finite battery output")
    # Error relative to full scale, including cancellation at the voltage knee.
    scale = {"current": 52.35, "voltage": 16.8}[kernel]
    error = max(abs(a - b) for a, b in zip(values, expected, strict=True))
    if error > LIMIT * scale:
        raise ValueError(f"{kernel} exceeds full-scale tolerance: {error}")
    return {"max_absolute_error": error, "full_scale": scale, "relative_limit": LIMIT}


def flags(generator, kernel):
    flags = [f"-DWIDTH={WIDTH[kernel]}", f"-DBATCH={BATCH}"]
    if generator == "rumoca":
        flags.append("-DRUMOCA")
    if generator.startswith("casadi-"):
        flags.append("-DCASADI")
    return flags


def reference(generator, kernel):
    if generator == "loop":
        return "step", [HERE / "battery_reference.c"]
    import battery_generators

    return battery_generators.generate(generator, kernel)


def configure(kernel, report, digest):
    import hashlib

    if (
        digest(SOURCE)
        != "cb2b6305ec5d3a1667aae74515810200d1143264067dae09bd87cd141b7209ed"
        or digest(FIXTURE)
        != "96343c8c48d3e1efb79aa0e2cf4ef69bddc3e4f29ae0431eded1b738672f5bff"
    ):
        raise ValueError("battery source or fixture changed")
    report.pop("sx_symforce_scaled_error_limit")
    report.pop("budget_sha256")
    report.pop("parity_sha256")
    report.update(
        kernel=kernel,
        fixture_sha256=digest(FIXTURE),
        original_sha256=digest(SOURCE),
        inputs_sha256=hashlib.sha256(input_stream(kernel)).hexdigest(),
        calls_per_timing_sample=BATCH,
        timer="Batch mean per invocation using CLOCK_MONOTONIC and CLOCK_PROCESS_CPUTIME_ID, timer overhead included.",
        rumoca_limits=LIMITS[kernel],
    )
    if report["inputs_sha256"] != LIMITS[kernel]["inputs_sha256"]:
        raise ValueError("battery input stream changed")
    if report["excluded_by_smoke"]:
        report["excluded_by_smoke"].append("sympy")
    else:
        report["requested"].append("sympy")
    Path("inputs.bin").write_bytes(input_stream(kernel))
    return {
        "fixture": FIXTURE,
        "model": f"BatteryComparison.{kernel.title()}",
        "target": "galec-production",
        "battery": kernel,
    }


LIMITS = {
    "current": {
        "flash": 144,
        "instance": 80,
        "stack": 136,
        "peak": 216,
        "inputs_sha256": "5d830c5db5a5629394e5d5c6a4e91d9c17eb8110c484e1f36fbf7891fbed7c9b",
        "outputs_sha256": "95fbdd2158739b2385eace821b029e92b0453b1d2162fe6ec1f6447973264caf",
    },
    "voltage": {
        "flash": 256,
        "instance": 64,
        "stack": 136,
        "peak": 200,
        "inputs_sha256": "f6510680d163163da595f5ca61fb19458ff2186135c7a37b04688f186ae08a35",
        "outputs_sha256": "2a7d98aebcb7139364587d59d1a9b386422144a5e846ee155213ae18dc6b70fd",
    },
}


def validate(results, kernel):
    for name, result in results.items():
        if (
            name in ("rumoca", "loop")
            and result["host"]["outputs_sha256"] != LIMITS[kernel]["outputs_sha256"]
        ):
            raise ValueError(f"{name} changed the pinned battery output")
        if result["arm"]["linked_allocation_symbols"]:
            raise ValueError(f"{name} has linked allocator symbols")
    arm = results["rumoca"]["arm"]
    if (
        arm["stack_bound_bytes"] is None
        or arm["stack_bound_bytes"] > LIMITS[kernel]["stack"]
        or arm["peak_ram_bound_bytes"] > LIMITS[kernel]["peak"]
        or arm["linked_step_bytes"]["flash"] > LIMITS[kernel]["flash"]
        or arm["caller_storage"]["instance_including_scratch_bytes"]
        > LIMITS[kernel]["instance"]
    ):
        raise ValueError("battery size or RAM budget exceeded")
