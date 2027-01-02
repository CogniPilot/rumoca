"""Generate reference kernels from the pinned Modelica fixture's equations."""

import shutil
from pathlib import Path

HERE = Path(__file__).resolve().parent
HEADER = "GeneratorComparison_DiscreteProcessCovariance.h"


def equations(a, g, q, dt, identity, product, sixth):
    def transform(t, x):
        return product(product(t, x), t.T)

    def transition(t):
        scaled = a * t
        square = product(scaled, scaled)
        return identity + scaled + square * 0.5 + product(square * sixth, scaled)

    noise = transform(g, q)
    raw = (dt / 6) * (
        noise
        + 4 * transform(transition(dt * 0.5), noise)
        + transform(transition(dt), noise)
    )
    return (raw + raw.T) * 0.5


def casadi_generate(name):
    import casadi as ca

    mat = ca.MX if name == "casadi_mx_dpc" else ca.SX
    inputs = [
        mat.sym("A", 15, 15),
        mat.sym("G", 15, 12),
        mat.sym("Q", 12, 12),
        mat.sym("dt"),
    ]
    output = equations(*inputs, mat.eye(15), ca.mtimes, 1 / 6)
    fun = ca.Function(name, inputs, [output])
    fun.generate(name + ".c", {"casadi_real": "float", "with_header": True})
    return f"""#include "{name}.h"
#define CASADI {name}
#define ARG_COUNT {name}_SZ_ARG
#define RESULT_COUNT {name}_SZ_RES
#define WORK_COUNT {name}_SZ_W
#define INTEGER_COUNT {name}_SZ_IW
"""


def symforce_generate():
    import symforce

    symforce.set_symbolic_api("symengine")
    symforce.set_epsilon_to_symbol()
    from symforce import codegen
    from symforce import symbolic as sf
    from symforce.values import Values

    def matrix(name, rows, cols):
        return sf.Matrix(rows, cols, lambda i, j: sf.Symbol(f"{name}_{i}_{j}"))

    inputs = Values(
        A=matrix("A", 15, 15),
        G=matrix("G", 15, 12),
        Q=matrix("Q", 12, 12),
        dt=sf.Symbol("dt"),
    )
    output = equations(
        *inputs.values(), sf.Matrix.eye(15), lambda a, b: a * b, sf.Rational(1, 6)
    )
    generator = codegen.Codegen(
        inputs=inputs,
        outputs=Values(covariance=output),
        name="symforce_dpc",
        config=codegen.CppConfig(),
        return_key="covariance",
    )
    generator.generate_function(output_dir=".", skip_directory_nesting=True)
    shutil.copyfile(HERE / "sf_inst.cc", "sf_inst.cc")


def reference(generator):
    # Called in a new artifact directory. CasADi emits into the current directory.
    name = generator.replace("-", "_") + "_dpc"
    declarations = ""
    if generator == "loop":
        declarations = "#define LOOP\n"
        shutil.copyfile(HERE / "loop_dpc.c", "loop_dpc.c")
    elif generator == "symforce":
        symforce_generate()
    else:
        declarations = casadi_generate(name)
    Path(HEADER).write_text(
        "#pragma once\n#define REFERENCE\n" + declarations + '#include "reference.h"\n'
    )
    return name
