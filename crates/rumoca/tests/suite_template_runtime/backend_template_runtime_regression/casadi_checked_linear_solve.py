"""Check the issued solver against the analytic 2x2 solution and derivative."""
import importlib.util
import math
import sys

import casadi as ca
import numpy as np

spec = importlib.util.spec_from_file_location("generated", sys.argv[1])
model = importlib.util.module_from_spec(spec)
spec.loader.exec_module(model)


def expect_failure(call, marker=""):
    try:
        call()
    except RuntimeError as exc:
        assert marker in str(exc), exc
    else:
        raise AssertionError("invalid system returned a result")


for rhs in (model.rhs, ca.Function.deserialize(model.rhs.serialize())):
    def evaluate(a):
        return rhs(0.0, [0, 0], [], [a])

    for a in [0.0, 0.999999, 1.0, -1.0, math.nan, math.inf, -math.inf, 0.5]:
        if not math.isfinite(a):
            expect_failure(lambda: evaluate(a), "LinearSolve.NonFinite.matrix")
        elif abs(a) == 1:
            expect_failure(lambda: evaluate(a))
        else:
            expected = np.array([1 - 2 * a, 2 - a]) / (1 - a * a)
            np.testing.assert_allclose(np.array(evaluate(a)).ravel(), expected, rtol=1e-9)
    p = ca.MX.sym("p")
    jac = ca.Function("jacobian_p", [p], [ca.jacobian(rhs(0, [0, 0], [], p), p)])
    np.testing.assert_allclose(np.array(jac(0)).ravel(), [-2, -1], atol=1e-12)

# A component must not escape when its sibling is invalid.
expect_failure(lambda: model._linsolve_component([1, 0, 0, 1], [1, math.nan], 2, 0),
               "LinearSolve.NonFinite.rhs")
expect_failure(lambda: model._linsolve_component([1, 0, 0, 0.5], [1, 1e308], 2, 0),
               "LinearSolve.NonFinite.solution")
print("CasADi solve controls passed")
