"""Use each generator's native differentiation interface on the same 3-to-2 map."""

from pathlib import Path

HERE = Path(__file__).resolve().parent


def bilinear(x):
    return x[0] * x[1] + x[2], x[1] * x[2] - x[0]


def casadi(mx):
    import casadi as ca

    matrix = ca.MX if mx else ca.SX
    x = matrix.sym("x", 3)
    direction = matrix.sym("direction", 3)
    seed = matrix.sym("seed", 2)
    y = ca.vertcat(*bilinear(x))
    jac = ca.jacobian(y, x)
    forward = ca.jtimes(y, x, direction)
    reverse = ca.jtimes(y, x, seed, True)
    result = ca.densify(ca.vertcat(y, ca.vec(jac.T), forward, reverse))
    joint = ca.Function("joint", [x, direction, seed], [result])
    joint.generate("joint.c", {"casadi_real": "float", "with_header": True})
    return [Path("joint.c"), HERE / "casadi_step.c"]


def symforce_cpp():
    import symforce

    symforce.set_symbolic_api("symengine")
    symforce.set_epsilon_to_symbol()
    from symforce import codegen
    from symforce import symbolic as sf
    from symforce.values import Values

    x = sf.V3.symbolic("x")
    direction = sf.V3.symbolic("direction")
    seed = sf.V2.symbolic("seed")
    y = sf.V2(*bilinear(x))
    jac = y.jacobian(x)
    result = sf.Matrix([*y, *jac, *(jac * direction), *(jac.T * seed)])
    generator = codegen.Codegen(
        inputs=Values(x=x, direction=direction, seed=seed),
        outputs=Values(result=result),
        name="joint",
        config=codegen.CppConfig(),
        return_key="result",
    )
    generator.generate_function(output_dir=".", skip_directory_nesting=True)
    return [HERE / "symforce_step.cc"]
