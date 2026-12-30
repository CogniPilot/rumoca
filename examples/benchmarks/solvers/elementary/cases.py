"""Reproducible IEEE inputs and an independent correctly rounded MPFR oracle."""

from itertools import product
import math
import operator
import random
import struct

import gmpy2 as mp


def bits(x, width):
    fmt = ">f" if width == 32 else ">d"
    try:
        return int.from_bytes(struct.pack(fmt, x), "big")
    except OverflowError:
        return bits(math.copysign(math.inf, x), width)


def number(b, width):
    return struct.unpack(">f" if width == 32 else ">d", b.to_bytes(width // 8, "big"))[0]


def reference(op, rows):
    name, width, arity = op["name"], op["width"], op["arity"]
    exact = {"pow": operator.pow, "mul_add": mp.fma, "abs": abs, "ceil": mp.rint_ceil,
             "floor": mp.rint_floor, "trunc": mp.rint_trunc}
    fn = exact[name] if name in exact else getattr(mp, name)
    # Round in the target format including gradual underflow. Converting an
    # arbitrary-precision intermediate to binary64 and then binary32 can round twice.
    with mp.context(mp.ieee(width)):
        return [bits(float(fn(*(mp.mpfr(number(b, width)) for b in row[:arity]))), width)
                for row in rows]


def interval(name):
    if name in ("acos", "asin"):
        return -1, 1
    if name in ("log", "log10", "pow", "sqrt"):
        return 0.01, 16
    if name in ("exp", "expm1", "sinh", "cosh", "tanh"):
        return -8, 8
    return -16, 16


def edges(name, width):
    near = [0.0, 0.5, 1.0, 2.0, math.pi / 4, math.pi / 2, math.pi, math.tau]
    if name in ("sin", "cos", "tan"):
        near += [n * math.pi / 2 for n in (3, 7, 256, 2**17, 2**30, 2**53)]
    if name in ("exp", "expm1", "sinh", "cosh", "tanh"):
        near += [3.725293851175593e-9, 0.3465735912322998, 1.0397205352783203]
        for n in (1, 2, 31, 32, 63, 128, 512, 992, 1022, 1024, 1074):
            near.extend([(n + offset) * math.log(2) for offset in (-0.5, 0, 0.5)])
        near += [math.log(2) * n for n in (126, 150, 1075)]
    sign, inf = 1 << (width - 1), bits(math.inf, width)
    anchors = [0, 1, 1 << (23 if width == 32 else 52), inf, inf + 1, bits(math.nan, width)]
    anchors += [bits(x, width) for x in near]
    return sorted({s | (b + delta) for b in anchors for delta in range(-2, 3)
                   for s in (0, sign) if 0 <= b + delta < sign})


def batch(op):
    name, width, arity = op["name"], op["width"], op["arity"]
    # Do not use Python's salted hash. Both implementations get identical inputs.
    rng = random.Random(f"rumoca/{name}/{width}")
    lo, hi = interval(name)
    timed = []
    for _ in range(1024):
        values = [rng.uniform(lo, hi), rng.uniform(-4, 4), rng.uniform(-4, 4)]
        timed.append([bits(x, width) for x in values[:arity]] + [0] * (3 - arity))
    special = edges(name, width)
    check = [tuple(row) for row in timed]
    for i, b in enumerate(special):
        check.append(tuple([b, special[-1-i], special[i//2]][:arity] + [0] * (3 - arity)))
    if arity > 1:
        corners = [bits(x, width) for x in (0., -0., 1., -1., 2., -2., 0.5, -0.5,
                                           math.inf, -math.inf, math.nan)]
        corners.extend((1, bits(math.inf, width) - 1))
        check.extend(row + (0,) * (3 - arity) for row in product(corners, repeat=arity))
    if name == "mul_add":
        # Subtract the rounded product to expose accidental unfused evaluation.
        for a, b, _ in timed:
            check.append((a, b, bits(-number(a, width)*number(b, width), width)))
    if name == "hypot":
        # Probe both sides of the rescaling thresholds, the small-operand
        # shortcut, gradual underflow and near-overflow of the final norm.
        for exponent in (-1074, -1022, -450, -449, 0, 510, 511, 1023):
            x = bits(2.0**exponent, width)
            for shift in (0, 1, 27, 63, 64, 65):
                y = bits(2.0**(exponent-shift), width)
                for a, b in product(range(max(0, x-2), x+3), range(max(0, y-2), y+3)):
                    check.extend(((a, b, 0), (b, a, 0)))
    if name == "exp" and width == 64:
        # Include every half-integer range-reduction transition in binary64.
        for n in range(-1075, 1025):
            center = bits((n+0.5)*math.log(2), width)
            check.extend((center+offset, 0, 0) for offset in range(-2, 3))
    if name == "pow":
        for a in (0.5, 2., -2., 1.0000001192092896, math.nextafter(1., 2.)):
            for b in (127, 128, -149, -150, 1023, 1024, -1074, -1075, 1e9):
                check.append((bits(a, width), bits(b, width), 0))
    check.extend(tuple([rng.getrandbits(width) for _ in range(arity)] + [0]*(3-arity))
                 for _ in range(2048))
    return {"check": list(dict.fromkeys(check)), "timed": timed}
