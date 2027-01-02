# SPDX-License-Identifier: Apache-2.0
"""Standalone reference code for the two BatteryComparison scalar kernels.

Adapted from RumPakStd.Entities.Rdd2.Battery, using the same fixed defaults
and integer power evaluation trees as the Modelica comparison blocks.
"""

import sys
from pathlib import Path


def cube(value):
    return (value * value) * value


def equations(kernel, x, select):
    def positive(value):
        return select(value < 0, 0, value)

    def cap(value):
        return select(value > 1, 1, value)

    if kernel == "current":
        current = 0.35
        for value in x:
            current += 13 * cube(cap(select(value < 0, -value, value)))
        return current
    q = cap(positive(x[0]))
    q3 = cube(q)
    r3 = cube(1 - q)
    r6 = r3 * r3
    cell = 3.25 + 0.34 * (1 - cube(r6)) + 0.36 * q + 0.25 * (q3 * q3)
    resistance = 0.028 * (1 + 0.85 * r3)
    return positive(4 * cell - resistance * positive(x[1]))


def casadi(generator, kernel, count):
    import casadi as ca

    matrix = ca.MX if generator == "casadi-mx" else ca.SX
    x = matrix.sym("x", count)
    y = equations(kernel, ca.vertsplit(x), ca.if_else)
    function = ca.Function("battery", [x], [y])
    function.generate("battery.c", {"casadi_real": "float", "with_header": True})
    # Include the generated arg/res tables and workspaces in GCC stack usage.
    Path("step.c").write_text("""#include "battery.h"
int step(const float *x, float *y) {
    const float *args[battery_SZ_ARG] = {x};
    float *results[battery_SZ_RES] = {y};
#if battery_SZ_W
    float work[battery_SZ_W];
#else
    float *const work = 0;
#endif
#if battery_SZ_IW
    casadi_int integers[battery_SZ_IW];
#else
    casadi_int *const integers = 0;
#endif
    return battery(args, results, integers, work, 0);
}
""")
    return [Path("battery.c"), Path("step.c")]


# SymPy and SymEngine canonicalize repeated products into powers. Print
# those powers with the required multiplication trees, never libm pow.
POWERS = """static inline float square(float a) { return a*a; }
static inline float cube(float a) { return square(a)*a; }
static inline float sixth(float a) { float b = cube(a); return b*b; }
static inline float eighteenth(float a) { return cube(sixth(a)); }
"""


class Products:
    def _print_Pow(self, expr, **kwargs):
        helper = {2: "square", 3: "cube", 6: "sixth", 18: "eighteenth"}[expr.exp]
        return f"{helper}({self._print(expr.base)})"


def sympy(kernel, count):
    import sympy as sp
    from sympy.codegen.ast import float32, real
    from sympy.printing.c import C99CodePrinter

    class Printer(Products, C99CodePrinter):
        pass

    # Piecewise rewrites some ordered comparisons into complements, which
    # changes behavior on NaN. Preserve the ordered select through CSE.
    emit = Printer(
        {"type_aliases": {real: float32}, "user_functions": {"choose": "choose"}}
    ).doprint
    inputs = [sp.Symbol(f"v{i}", real=True) for i in range(count)]
    formula = equations(kernel, inputs, sp.Function("choose", real=True))
    bindings, (result,) = sp.cse(formula, symbols=sp.numbered_symbols("t"))
    lines = [
        POWERS,
        "static inline float choose(int test, float a, float b) { return test ? a : b; }",
        "void step(const float *x, float *y) {",
    ]
    for i, name in enumerate(inputs):
        lines.append(f"    const float {name} = x[{i}];")
    for name, expr in bindings:
        lines.append(f"    const float {name} = {emit(expr)};")
    lines.append(f"    *y = {emit(result)};\n}}\n")
    Path("step.c").write_text("\n".join(lines))
    return [Path("step.c")]


def symforce(kernel, count):
    import symforce

    symforce.set_symbolic_api("symengine")
    if "symforce.symbolic" not in sys.modules:
        symforce.set_epsilon_to_symbol()
    from symforce import codegen
    from symforce import symbolic as sf
    from symforce.codegen.backends.cpp.cpp_code_printer import CppCodePrinter
    from symforce.values import Values

    class Printer(Products, CppCodePrinter):
        pass

    class Config(codegen.CppConfig):
        def printer(self):
            return Printer()

    def select(test, yes, no):
        return sf.Piecewise((yes, test), (no, True))

    variables = [sf.Symbol(f"v{i}") for i in range(count)]
    formula = equations(kernel, variables, select)
    generator = codegen.Codegen(
        inputs=Values(**{str(v): v for v in variables}),
        outputs=Values(result=formula),
        name="battery",
        config=Config(),
        return_key="result",
    )
    generator.generate_function(output_dir=".", skip_directory_nesting=True)
    arguments = ", ".join(f"x[{i}]" for i in range(count))
    Path("step.cc").write_text(
        POWERS
        + f"""#include "battery.h"
extern "C" void step(const float *x, float *y) {{
    *y = sym::Battery<float>({arguments});
}}
"""
    )
    return [Path("step.cc")]


def generate(generator, kernel):
    """Write one standalone kernel in a fresh output directory."""
    count = {"current": 4, "voltage": 2}[kernel]
    if generator in ("casadi-mx", "casadi-sx"):
        units = casadi(generator, kernel, count)
    else:
        units = {"symforce": symforce, "sympy": sympy}[generator](kernel, count)
    return "step", units
