# Codegen Examples

Use [SympyDecay](../models/SympyDecay.mo) to check a rate and its
derivatives before putting a model in a training loop. The same equation
describes the fraction of a reactant remaining or the voltage across a
discharging capacitor divided by its initial voltage. Interpret time in
seconds and `k` in inverse seconds. The file uses plain `Real` values.

- Modelica states the law `der(x) = -k*x` with `x` starting at 1.
- At the default `k = 0.5`, the trajectory is `x(t) = exp(-0.5*t)`.
- At a separate test point `x = 3` the rate is −1.5. This point lies
  outside the trajectory starting at 1. The partial derivatives of
  the **rate** with respect to `x` and `k` are −0.5 and −3. These differ
  from the sensitivity of a **trajectory** to `k`, which is `-t*x(t)`
  for this initial condition.

## Check the equation with the CLI

Start at the repository root with `rumoca` on your path. This model needs
no external Modelica libraries. The following commands use a POSIX shell.

```bash
mkdir -p examples/codegen/gen
rumoca sim examples/models/SympyDecay.mo --model SympyDecay \
  --t-end 10 --dt 0.01 -o examples/codegen/gen/decay.csv
rumoca compile examples/models/SympyDecay.mo --model SympyDecay \
  --inspect jacobian --at x=3@0 --format json
```

Expect 1,001 samples in `decay.csv`, ending near 0.006738. In the JSON,
compare `state_jacobian.matrix` and `parameter_jacobian.matrix` with the
two partial derivatives above.

## Compare JAX with CasADi

Use a Python environment with JAX, CasADi and NumPy installed. The
generated modules run independently of the Rumoca Python binding. From
the same directory, render both targets and run the check.

```bash
out=examples/codegen/gen
rumoca compile examples/models/SympyDecay.mo --model SympyDecay \
  --target jax-ode -o "$out/sympy_decay_jax"
rumoca compile examples/models/SympyDecay.mo --model SympyDecay \
  --target casadi-ode -o "$out/sympy_decay_casadi"
python - <<'PYTHON'
from pathlib import Path
import json
import sys

import casadi as ca
import jax
import jax.numpy as jnp
import numpy as np
from jax.experimental import checkify

out = Path("examples/codegen/gen")
folder = out / "sympy_decay_jax"
sys.path[:0] = [str(folder), str(out / "sympy_decay_casadi")]
import SympyDecay_jax_ode as j
import SympyDecay_casadi_ode as c

receipt = json.loads((folder / "SympyDecay_jax_abi.json").read_text())
assert receipt["target"] == "jax-ode"
assert receipt["rhs_abi"] == j.RHS_ABI == "array-v1"
for model in (j, c):
    assert model.STATE_NAMES == ["x"] and model.PARAM_NAMES == ["k"]
    assert model.INPUT_NAMES == []

args = (0.0, jnp.array([3.0]), jnp.zeros(0), jnp.array([0.5]))
error, rate = jax.jit(j.rhs_checked)(*args)
error.throw()
partials = jax.jacfwd(j.rhs_unchecked_math, argnums=(1, 3))
error, (dx, dk) = jax.jit(checkify.checkify(partials))(*args)
error.throw()
jax_values = [float(rate[0]), float(dx[0, 0]), float(dk[0, 0])]

symbols = c.rhs.sx_in()
f = c.rhs(*symbols)
evaluate = ca.Function("evaluate", symbols, [
    f, ca.jacobian(f, symbols[1]), ca.jacobian(f, symbols[3])
])
values = evaluate(0.0, ca.DM([3.0]), ca.DM.zeros(0), ca.DM([0.5]))
casadi_values = [float(v) for v in values]

for row in (jax_values, casadi_values):
    np.testing.assert_allclose(row, [-1.5, -0.5, -3.0])
    print(row)
PYTHON
```

Both lines should read `[-1.5, -0.5, -3.0]`. The four arguments are time,
state vector, input vector (empty here) and parameter vector. Keep the
JAX module with its `*_jax_abi.json` file. This example checks the
`array-v1` convention. Models with a fallible linear solve can instead
return `(error, derivative)` from `rhs`. The `rhs_checked` call above
returns that pair for either convention. Consume the error on the host
before using the result. This status covers generated checks and does
not certify arbitrary input domains.

## Try a circuit and a neural ODE

These two simulations use the same CLI and CSV format. Run them from the
repository root. Both models are self-contained.

```bash
rumoca sim -c examples/simulation/rumoca-scenario.switched_rlc.toml -o circuit.csv
rumoca sim -c examples/simulation/rumoca-scenario.neural_ode_tensor.toml -o neural.csv
```

- [Switched RLC circuit](../models/SwitchedRLC.mo). A 24 V source turns on
  just after 0.5 s. Plot voltage `V` and inductor current `i_L` against
  time on separate axes. By 10 s, expect about 24 V and 0.24 A. At steady
  state the capacitor carries no current and the 100 Ω resistor draws
  24/100 A. Check `i_L = i_R + i_C` throughout the transient.
- [Neural ODE](../models/NeuralODETensor.mo). A network with two hidden
  layers of width 32 maps the state to its derivative. Plot `x[2]` against
  `x[1]` to see the phase portrait. With the supplied weights, the state
  starts at (1, 0) and reaches about (0.658, 0.232) at 8 s. Check that
  `radius` is the length of this vector. The run evaluates fixed weights
  without training them. Warning `WD001` explains why changing `nHidden`
  requires translation again.

These examples exercise simulation. A switched model can need events
that an explicit RHS export does not support.

## Other exports and scenarios

To use the repository Rust toolchain directly, run these commands from
the repository root. Outputs go under `examples/codegen/gen/`, which
Git ignores.

```bash
cargo run -p rumoca -- \
  compile examples/models/SympyDecay.mo \
  --model SympyDecay \
  --target jax-ode \
  --output examples/codegen/gen/sympy_decay_jax

cargo run -p rumoca -- \
  compile examples/models/SympyDecay.mo \
  --model SympyDecay \
  --target examples/codegen/checked_dae_report \
  --output examples/codegen/gen/sympy_decay_checked_dae_report

cargo run -p rumoca -- \
  compile examples/models/SympyDecay.mo \
  --model SympyDecay \
  --target examples/codegen/custom_checked_variables.jinja \
  --output examples/codegen/gen/sympy_decay_custom_checked_variables.txt

cargo run -p rumoca -- \
  compile examples/models/GalecCounter.mo \
  --model GalecCounter \
  --target galec-production \
  --output examples/codegen/gen/galec_counter_production
```

The matching `task = "codegen"` scenarios are for the code generation
editor or Python's `Session.run_scenario`. For example, with the matching
Rumoca Python package installed, call
`run = rumoca.Session().run_scenario("examples/codegen/rumoca-scenario.sympy_decay_jax_ode.toml")`
after `import rumoca`. Inspect `run.output_paths` on the returned run.
`rumoca sim -c` expects a simulation scenario with `[sim]`.


- `rumoca-scenario.sympy_decay_jax_ode.toml`: JAX module and calling-convention receipt.
- `rumoca-scenario.galec_counter_production.toml`: GALEC/eFMI Production
  Code target (`.alg` plus generated C).
- `rumoca-scenario.sympy_decay_c_ode.toml`: checked ODE RHS C target.
- `rumoca-scenario.sympy_decay_checked_dae_report.toml`: custom target
  directory that renders a readable report from the canonical checked DAE
  projection.
- `rumoca-scenario.sympy_decay_custom_checked_variables.toml`: direct raw
  Jinja template over the canonical checked DAE projection.

Custom target directories and direct templates live beside scenarios:

- `checked_dae_report/`
- `custom_checked_variables.jinja`
