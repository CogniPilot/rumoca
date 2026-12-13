"""Execute the generated CasADi affine residual with two inertias."""
import importlib.util
import math
import sys

import numpy as np

spec = importlib.util.spec_from_file_location("generated_affine_drive", sys.argv[1])
model = importlib.util.module_from_spec(spec)
spec.loader.exec_module(model)
assert model.PARAM_NAMES == ["inertia"] and model.DEFAULT_P == [0.5]

for inertia, expected_rhs, expected_speed in (
    (0.5, 2.0, 0.19333333333333333),
    (1.0, 1.0, 0.09833333333333333),
):
    params = model.init_params([inertia])
    initial = model.init_state(params)
    assert initial == [0.0]
    rhs = np.asarray(model.rhs(0.0, initial, [3.0], params)).item()
    assert math.isclose(rhs, expected_rhs, abs_tol=1e-12)
    # Advance the initialized state to 0.1 using an explicit midpoint step.
    midpoint = initial[0] + 0.05 * rhs
    midpoint_rhs = np.asarray(model.rhs(0.05, [midpoint], [3.0], params)).item()
    final = initial[0] + 0.1 * midpoint_rhs
    assert math.isclose(final, expected_speed, abs_tol=1e-12)
    refreshed = model.algebraic_refresh(0.1, [final], [3.0], params)
    assert np.isfinite(refreshed).all()
