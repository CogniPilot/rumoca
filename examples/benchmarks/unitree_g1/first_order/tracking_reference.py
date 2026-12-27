# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Optional comparison adapter for the compiled Modelica tracking score.

The gradient experiment is independent of replay layout. Keep the upstream
forward reward, critic labels and task evaluation intact. Only the Jacobian
of the coarse planar reward term receives the auxiliary score's derivative.
"""

from functools import wraps
import runpy
import warnings

import jax
import jax.numpy as jnp
from nablapo.tasks.joystick import env


def load_score(module):
    # The standalone JAX ODE export enables double precision on import. Restore
    # the benchmark's precision before tracing any arithmetic or training code.
    previous = jax.config.jax_enable_x64
    try:
        generated = runpy.run_path(str(module))
    finally:
        jax.config.update("jax_enable_x64", previous)
    if previous or generated["N_Y"] != 1 or generated["INPUT_NAMES"] != ["residual[1]", "residual[2]"]:
        raise RuntimeError("expected FP32 and two scalar velocity inputs")

    def score(error):
        with warnings.catch_warnings():
            # JAX canonicalizes the standalone float64 declarations to the
            # benchmark's float32 dtype. Check the actual result before use.
            warnings.filterwarnings("ignore", message=r"Explicitly requested dtype .*float64.*")
            value = generated["rhs"](0., jnp.zeros(1), error, generated["DEFAULT_P"])[0]
        if value.dtype != jnp.float32:
            raise RuntimeError("unexpected guidance precision")
        return value

    return score


def add_guidance(base_value, auxiliary):
    return base_value + (auxiliary - jax.lax.stop_gradient(auxiliary))


def attach(module):
    score = load_score(module)
    original = env.JoystickEnv.term_values
    traced = []

    @wraps(original)
    def terms(self, prev, state, action):
        values = original(self, prev, state, action)
        inverse = env.mjm.quat_inv(env.yaw_quat(state.dx.qpos[3:7]))
        measured = env.mjm.rotate(state.dx.qvel[:3], inverse)
        support = score(measured[:2] - state.xi.cmd[:2])
        values["v_lin"] = add_guidance(values["v_lin"], support)
        if not traced:
            traced.append(True)
        return values

    env.JoystickEnv.term_values = terms
    return traced
