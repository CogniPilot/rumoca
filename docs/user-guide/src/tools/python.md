# Python API

Use Python 3.10 or later in a virtual environment. A `Session` owns
compiler caches and source roots. Load a `Model` once and reuse it for
simulation, parameter sweeps or export to another tool.

Choose the extras you need. The complete walkthrough uses `rumoca[all]`.
For just the first block use `python -m pip install "rumoca[data,plot]"`.
Quote package names containing brackets if your shell expands wildcards.
When working from a checkout, use a wheel built from the same revision.

```bash
pip install rumoca            # core
pip install rumoca[data]      # + numpy/pandas (result.to_numpy / to_dataframe)
pip install rumoca[plot]      # + matplotlib (result.plot)
pip install rumoca[casadi]    # + casadi   (model.to_casadi)
pip install rumoca[jax]       # + jax      (model.to_jax)
pip install rumoca[all]       # everything, incl. the %%modelica magic
```

The core package supports compilation and simulation. Add `plot` for
`result.plot()` or `data` for NumPy and pandas conversions.

## Quick start

Run these examples from the Rumoca repository root. They use the tracked
[`SympyDecay`](https://github.com/CogniPilot/rumoca/blob/main/examples/models/SympyDecay.mo)
model, whose equation is `der(x) = -k*x`. Think of `x` as a
fraction remaining and `k` as a rate per second. The file uses plain
`Real` values without unit annotations. The same law describes a
first-order reaction or the normalized voltage of a discharging capacitor.

```python
from pathlib import Path
import rumoca as rm

session = rm.Session()
m = session.load("examples/models/SympyDecay.mo", model="SympyDecay")
m                                  # repr shows a summary
m.parameters["k"].value            # 0.5
m.parameters["k"].kind             # "tunable"
m.states["x"]                     # VariableInfo

r = m.simulate(t=(0, 10), dt=0.01)
r.plot("x")                        # needs rumoca[plot]
df = r.to_dataframe()              # needs rumoca[data]
```

Check `r["x"][-1]` against `exp(-0.5 × 10) ≈ 0.006738`. The 1,001
samples include both endpoints. The output interval `dt` is 0.01 s.
The solver can take different internal steps. If you only installed
the core package, omit the plot and dataframe calls.

Compile from a string with `session.loads(source, model=...)`. Keep and reuse
the `Session`; it owns source roots and compiler caches.

Or load everything from a `rumoca-scenario.toml` in one call — its model, source
roots, and solver settings (paths resolved relative to the file):

```python
scenario = "examples/simulation/rumoca-scenario.sympy_decay.toml"
session, model, config = rm.Session.from_scenario(scenario)
r = model.simulate(t=(0, 10), config=config)   # config carries solver/dt
```

For build systems and scenario-driven runs, use the session scenario entry
point:

```python
session = rm.Session()
run = session.run_scenario(scenario)
run.status          # "completed"
run.output_paths    # generated reports, CSVs, codegen files, debug logs
run.result          # Result for batch simulation scenarios, otherwise None
run.codegen         # CodegenResult for codegen scenarios, otherwise None
```

Override the scenario end time and write a CSV in the current directory.

```python
session = rm.Session()
run = session.run_scenario(
    scenario,
    overrides={"t_end": 2.0, "mode": "lockstep", "output": str(Path("results.csv").resolve())},
)
```

Relative output paths are resolved beside the scenario file; an absolute path
as above writes into the current working directory.

## Inspecting a model

| Accessor | Returns |
| --- | --- |
| `m.states`, `m.algebraics`, `m.inputs`, `m.outputs` | `VarView` of `VariableInfo` |
| `m.parameters` | `ParamView` of `ParameterInfo` (`.value`, `.kind`) |
| `m.structure()` | `StructuralInfo` (counts, balance, BLT blocks, algebraic loops) |
| `m.to_dict("dae")` / `m.to_json("dae")` | Intermediate representation as a dictionary or JSON. Choose `"dae"` or `"flat"` |
| `m.provenance()` | class provenance of each class-typed component instance (list of dicts), computed when you ask |

Use `rm.targets()` to inspect the installed targets. Each target’s `ir`
describes its template input. The set includes `fmi`, `algorithm-code`
and `algorithm-block`. These target inputs are separate from the two
representations accepted by `m.to_dict` and `m.to_json`.

Views behave like sequences: `len(m.states)`, `m.states[0]`, `m.states["x"]`,
`for v in m.states`, `m.states.names`. An unknown name raises a `KeyError` that
suggests the closest match.

## Call a Modelica library from Python

Load a package directory or a `package.mo` file with `Session.load_library`. Tab completion lists the public packages, functions, and model classes after loading. Use `help()` or `inspect.signature()` to see the declared function arguments. You can also pass the source directly to `Session.loads_library`.

```python
library = session.loads_library("""
package Flight
  function scalePitch
    input Real command;
    output Real scaled;
  algorithm
    scaled := 0.5 * command;
  end scalePitch;
end Flight;
""")
assert library.scalePitch(0.8) == 0.4
```

In an IPython notebook, `%%modelica library --name flight` compiles calls against the package declared in the cell and binds its namespace to `flight`. A model class in the namespace is a constructor. For example, `flight.Examples.Servo(timeConstant=0.5)` returns a compiled `Model`.

The library interface currently supports pure functions with numeric and Boolean scalars and arrays. NumPy is used for arrays. Each Modelica external function needs a supported implementation in the selected Rumoca runtime. The Python binding reuses the compiled function wrapper for repeated `Real` inputs of the same shape.

## Parameter sweeps

Tunable parameters change without recompiling, so a sweep compiles once:

```python
for rate in [0.0, 0.05, 0.1]:
    r = m.with_params(k=rate).simulate(t=(0, 10))
    print(rate, r["x"][-1])
```

The three final fractions should be close to 1, 0.60653 and 0.36788.
At zero rate the state stays constant.

`m.simulate(params={...}, start={...})` applies overrides for a single run.
Overriding a **structural** parameter (one that affects sizing/instantiation)
raises `StructuralParamError`; it needs a recompile. Dependent parameter values
are recomputed when their tunable inputs change.
Overrides are keyed by scalar name, so an array parameter's elements are set
individually (`params={"w[3]": 2.0}`).

A structural parameter *can* be changed by re-instantiating the model — array
dimensions and conditional components re-evaluate:

```python
array_model = session.loads("""
model ArrayDecay
  parameter Integer n = 2 annotation(Evaluate=true);
  parameter Real k = 0.5;
  Real x[n](each start=1, each fixed=true);
equation
  for i in 1:n loop
    der(x[i]) = -k*x[i];
  end for;
end ArrayDecay;
""", model="ArrayDecay")
m3 = array_model.with_params(n=3, recompile=True)
r3 = m3.simulate(t=(0, 1), dt=0.1)
```

## Inputs and batch runs

`simulate(inputs={...})` drives a model's `input` variables over the run. Each
value is held (zero-order hold) until it next changes, and every change is
applied as an input event at its exact time:

- a number holds that value for the whole run;
- a `(times, values)` pair is a table: `values[i]` holds on
  `[times[i], times[i+1])`, the first value holds before `times[0]`, and the
  last value holds after the final time;
- a callable `f(t)` is sampled on the output grid (`dt`) and held between
  samples.

Array inputs are driven element by element (`"u[2]"`). The integrator restarts
at each change, so prefer a table to a callable when the signal changes rarely:
a callable is sampled at every output time.

`simulate_batch` runs one simulation per parameter set without a Python round
trip per run. The runs execute in parallel with the GIL released (`workers=`
defaults to the available cores) and return in order. `start` and `inputs` are
either one mapping shared by every run or a sequence with one mapping per run.
A failed run raises `SimulationError` naming its index; with
`return_exceptions=True`, its slot holds the exception instead:

```python
plant = session.loads("""
model DrivenDecay
  parameter Real k = 1;
  input Real u;
  Real x(start=0, fixed=true);
equation
  der(x) = -k*x + u;
end DrivenDecay;
""", model="DrivenDecay")
step = ([0.0, 1.0], [0.0, 1.0])  # u = 0 until t = 1, then 1
driven = plant.simulate(t=(0, 3), dt=0.01, inputs={"u": step})
runs = plant.simulate_batch(
    [{"k": k} for k in (0.5, 1.0, 2.0)],
    t=(0, 3), dt=0.01, inputs={"u": step}, return_exceptions=True,
)
finals = [run["x"][-1] for run in runs]
```

This example expects all three runs to succeed. With
`return_exceptions=True` check for exceptions before indexing results
from a new sweep. For the step at 1 s, the state at 3 s should be
`(1 - exp(-2*k))/k` for positive `k`. With `k = 1` this is about 0.86466.

## Live symbolic export

Both exports return a `SolveExport`. Use `state_names`, `input_names`
and `parameter_names` to order `x`, `u` and `p` in `rhs(t, x, u, p)`.
For `SympyDecay` the CasADi function returns the instantaneous rate.
For models requiring a supported affine projection the CasADi entry
point is a numeric wrapper. The JAX return type depends on the model.

```python
casadi_model = m.to_casadi()       # rhs is a differentiable ca.Function
jax_model = m.to_jax()
```

The JAX export adds the checked calls and calling-convention metadata
to the common `SolveExport` interface.

Inspect `jax_model.rhs_abi` (`array-v1` or `checked-status-v1`) before using
the default JAX call. To write one caller for both variants, use the
transformable checked entry point:

```python
import jax
import jax.numpy as jnp

t = 0.0
x = jnp.asarray(jax_model.default_states)
u = jnp.zeros(jax_model.n_inputs)  # SympyDecay has no external inputs
p = jnp.asarray(jax_model.default_parameters)
error, xdot = jax.jit(jax_model.rhs_checked)(t, x, u, p)
error.throw()                     # consume status on the host before using xdot
```

For this model `xdot` should be `[-0.5]` at the initial state.
The JAX error object reports checks in the generated code, such as a
singular linear solve. You still need to choose inputs in the domain
of functions such as `log` and `sqrt`.

For checked automatic differentiation, transform `rhs_unchecked_math`
with `jax.jacfwd` or `jax.jacrev`, then wrap that transform in
`jax.experimental.checkify.checkify`.
A plain `rhs_unchecked_math` call is only for a separately proven regular
domain. The eager `rhs_eager` boundary consumes the error on the host.

For [a runnable derivative check](https://github.com/CogniPilot/rumoca/blob/main/examples/codegen/README.md)
compare the partial derivatives of the rate in JAX and CasADi. With
branch-dependent domains, `jax.vmap` can evaluate both alternatives.
Use `jax.lax.map` when each sample needs scalar conditional evaluation.

For files, keep the full `m.codegen(target)` result. `m.render(target)`
concatenates the file contents for inspection. A concatenated JAX module
and JSON receipt cannot be imported as Python. `save_all` writes
all rendered files, including the ABI receipt for `jax-ode`. For CasADi
the following call writes `out/casadi/SympyDecay_casadi_ode.py`.

```python
written = m.codegen("casadi-ode").save_all("out/casadi")
```

For build systems that need a single callable operation, use:

```python
session = rm.Session()
written = session.codegen_file(
    "examples/models/GalecCounter.mo",
    "GalecCounter",
    "galec-production",
    "generated/galec",
)
```

## CMake Integration

CMake needs an executable build step, but downstream projects should not invent
a second Rumoca CLI. Use the Python interpreter as the executable and call the
stable API:

Save the following as `CMakeLists.txt` in the repository root, then configure
and build it with a Python interpreter that has Rumoca installed. It uses the
same tracked `GalecCounter` example as the Python code above:

```cmake
cmake_minimum_required(VERSION 3.20)
project(RumocaExamples NONE)
find_package(Python3 REQUIRED COMPONENTS Interpreter)

add_custom_command(
  OUTPUT "${CMAKE_CURRENT_BINARY_DIR}/rumoca-codegen.stamp"
  COMMAND "${Python3_EXECUTABLE}" -c
          "import pathlib, rumoca as rm; \
session = rm.Session(); \
session.codegen_file(r'${CMAKE_CURRENT_SOURCE_DIR}/examples/models/GalecCounter.mo', 'GalecCounter', \
'galec-production', r'${CMAKE_CURRENT_BINARY_DIR}/generated/galec'); \
pathlib.Path(r'${CMAKE_CURRENT_BINARY_DIR}/rumoca-codegen.stamp').write_text('ok\\n')"
  DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/examples/models/GalecCounter.mo"
  VERBATIM
)
add_custom_target(generate_rumoca ALL
  DEPENDS "${CMAKE_CURRENT_BINARY_DIR}/rumoca-codegen.stamp")
```

Append this target to run the tracked simulation scenario with
`cmake --build <build-directory> --target run_rumoca_scenario`:

```cmake
add_custom_target(run_rumoca_scenario
  COMMAND "${Python3_EXECUTABLE}" -c
          "import rumoca as rm; rm.Session().run_scenario(r'${CMAKE_CURRENT_SOURCE_DIR}/examples/simulation/rumoca-scenario.sympy_decay.toml')"
  VERBATIM
)
```

Reusable CMake modules should be thin wrappers around `Session.run_scenario`
and `Session.codegen_file`; they should not parse scenario TOML or probe
private binding names. Create one session per build step and reuse it for all
Rumoca work in that step so compiler caches stay warm.

## Jupyter: the `%%modelica` magic

Install `rumoca[notebook]` in the kernel environment and run `import rumoca`
in a first cell. Start the next cell with the magic shown below. It binds
`m` to the new model, replacing the earlier `SympyDecay` binding.

```text
%%modelica -m Decay --name m
model Decay Real x(start=1); equation der(x) = -x; end Decay;
```

`%%modelica sim ...` returns a `Result`; `%%modelica export casadi ...` returns a
`SolveExport`. `--name VAR` also binds the result into the notebook namespace.

Call `model.linearize(at={"x": 2.0, "u": 1.0})` on a compiled model to get a
typed `Linearization` with named axes, operating values, and the four matrices
`A`, `B`, `C`, and `D`. Use `at` for scalar state and input values. Any
omitted state keeps its model start value, and each input without a default
requires a value. `with_params` and `with_start` apply to the linearization.
The [F-16 control lab](../simulation/f16-control-design.md) uses this workflow
with python-control.

## Diagnostics

`rm.validate(path)` / `rm.validate_source(src)` return a list of `Diagnostic`
objects and never raise on model errors. `Session.load` / `Session.loads` /
`Model.simulate` raise the typed hierarchy — `RumocaError` and its subclasses
`ParseError`, `CompileError`, `SimulationError`, `StructuralParamError` — with a diagnostic message.

```python
diagnostics = rm.validate("examples/models/SympyDecay.mo")
invalid = rm.validate_source("model Broken Real x = ; end Broken;")
```

The required Linux x86_64 installed-wheel check is
`cargo xtask python test --require-guide`; it also runs in `cargo xtask verify full`.
It builds the current source unless `--wheel` supplies a wheel, and uses
`--python` to select an interpreter provisioned with the optional dependencies
above. The same check executes these Python and notebook examples, both CMake
build steps, and the four linked SympyDecay codegen scenarios. Other wheel
platforms run the base API checks without claiming this guide qualification.
