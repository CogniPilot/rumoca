"""Central differences are exact in real arithmetic for this quadratic map."""

import math
import struct

CASES = 64
LIMIT = 8 * 2**-23
FIELDS = {"primal": (0, 2), "jacobian": (2, 8), "jvp": (8, 10), "vjp": (10, 13)}


def inputs():
    # Exact dyadics first, then rounded binary32 samples. Include basis seeds.
    for i in range(CASES):
        modulus = 16 if i < CASES // 2 else 19
        row = [(((13 + j * 4) * i + j * j * 3) % 47 - 23) / modulus for j in range(8)]
        if i == 0:
            row = [0.0] * 8
        elif i <= 3:
            row[3:6] = [float(i == j) for j in range(1, 4)]
            row[6:] = [float(i % 2), float(1 - i % 2)]
        yield struct.unpack("<8f", struct.pack("<8f", *row))


def stream():
    probe = (math.nan, 1, 2, 3, 4, 5, 6, 7)
    return b"".join(struct.pack("<8f", *row) for row in [probe, *inputs()])


def reference(row):
    a, b, c, u, v, w, p, q = row

    def at(t, d, e, f):
        left, middle, right = a + t * d, b + t * e, c + t * f
        return right + left * middle, right * middle - left

    def difference(direction):
        hi, lo = at(1, *direction), at(-1, *direction)
        return [(h - l) / 2 for h, l in zip(hi, lo, strict=True)]

    columns = [difference(d) for d in [(1, 0, 0), (0, 1, 0), (0, 0, 1)]]
    jac = [entry for line in zip(*columns, strict=True) for entry in line]
    pullback = [p * r + q * s for r, s in columns]
    return (*at(0, 0, 0, 0), *jac, *difference((u, v, w)), *pullback)


def check(data):
    if len(data) != CASES * 13 * 4:
        raise ValueError("expected all 64 joint outputs")
    errors = {k: 0.0 for k in FIELDS}
    for i, (row, observed) in enumerate(
        zip(inputs(), struct.iter_unpack("<13f", data), strict=True)
    ):
        expected = reference(row)
        if not all(map(math.isfinite, observed)):
            raise ValueError(f"nonfinite AD output at case {i}")
        for field, (a, b) in FIELDS.items():
            for j in range(a, b):
                delta = abs(observed[j] - expected[j])
                errors[field] = max(errors[field], delta)
                tolerance = 0 if i < CASES // 2 else LIMIT * max(1, abs(expected[j]))
                if delta > tolerance:
                    raise ValueError(
                        f"{field} case {i}, component {j - a}: {observed[j]} vs {expected[j]}"
                    )
    return errors
