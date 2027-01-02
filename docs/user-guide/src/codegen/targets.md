# Targets and Templates

Choose a target for the next question you want to ask about your model.
For the rate of change at one point, use `--inspect eval` with `rumoca compile`. To follow a trajectory, use [`rumoca sim`](../tools/cli.md). To
differentiate the rate in your own Python code, export to JAX or CasADi.
An ODE right-hand side (RHS) returns the state derivative at one instant. Your
program chooses the integrator, step sizes and objective.

A target directory bundles a `target.toml` manifest and Jinja templates.
The manifest declares the intermediate representation (IR) the templates
receive and which compiler stages the target reads.

## Listing Targets

```bash
rumoca targets
```

The table uses the IR and mode spellings in `target.toml`. The CLI prints
`algorithm-code` and `algorithm-block` as `algorithmcode` and `algorithmblock`
in the IR column. The target IDs are the same in both places.

| Target | IR | Mode | Output |
|---|---|---|---|
| `casadi-ode` | solve | symbolic | CasADi RHS, symbolic for explicit assignments and numeric for supported affine projections |
| `jax-ode` | solve | symbolic | JAX RHS and a JSON receipt describing how to call it |
| `rust-fixed-ode` | solve | compiled | Fixed-size, allocation-free Rust explicit-ODE derivative kernel |
| `rust-ode` / `c-ode` | solve | compiled | Checked explicit-ODE derivative kernels |
| `cuda-ode` | solve | compiled | Batched CUDA explicit-ODE derivative kernel |
| `wgsl-ode` | solve | jit | Experimental WebGPU explicit-ODE kernels for browser execution |
| `mlir` | solve | compiled | Inspectable MLIR solve-kernel source with affine tensor loops |
| `flat-modelica` / `base-modelica` | flat | source-transform | Flattened Modelica-family interchange artifacts |
| `dae-modelica` | dae | source-transform | Modelica representation of the checked DAE |
| `fmi2` / `fmi3` | fmi | packaged | Source-code Model Exchange and Co-Simulation FMUs |
| `fmi-ls-dae` | fmi | packaged | Experimental FMI 3 source FMU with opt-in DAE mode for supported index-one models |
| `fmi-ls-wasm` | fmi | compiled | Experimental FMI 3 Co-Simulation component with direct Wasm emission and the shared Rust runtime |
| `fmi-ls-wasm-kernel` | fmi | compiled | The same experimental component with the shared FMI 3 C kernel compiled in, for a model with states, events, clocks, initialization equations or Strings |
| `galec` | algorithm-code | packaged | Algorithm Code eFMU container |
| `galec-production` | algorithm-block | packaged | Production Code eFMU container, rendered from the checked `SolveAlgorithmBlock` |
| `embedded-c-galec` | algorithm-block | compiled | GALEC-derived embedded C from the checked `SolveAlgorithmBlock`, without an eFMI container |

Build `rumoca` with `--features native-fmi-ls-build` to export a direct
`fmi-ls-wasm` component. Rumoca emits Wasm from Solve IR and links the
shared FMI runtime. The target supports stateless assignments and continuous
states with explicit derivatives and exact algebraic assignments. Models
that need algebraic projection, initialization equations or event iteration
remain outside this profile. The direct target also rejects clocks.
`fmi-ls-wasm-kernel` packages a clocked model whose equations read no
`previous()`. The FMI C profile cannot yet execute clocked `previous()`
history, so it refuses a clocked counter.

A `fmi-ls-wasm-kernel` component may import, besides its FMI contract, only
the 17 WASI 0.2.12 interfaces that the pinned Rust toolchain links in:
`wasi:cli/environment`, `exit`, `stdin`, `stdout`, `stderr`, `terminal-input`,
`terminal-output`, `terminal-stdin`, `terminal-stdout` and `terminal-stderr`;
`wasi:clocks/monotonic-clock` and `wall-clock`; `wasi:filesystem/types` and
`preopens`; and `wasi:io/error`, `poll` and `streams`. The build refuses any
other import. The toolchain's C library imports `exit-with-code` from
`wasi:cli/exit`, which Wasmtime 45 links only on request: a Wasmtime host sets
`cli_exit_with_code(true)` on `wasmtime_wasi::p2::bindings::sync::LinkOptions`
and links with `add_to_linker_with_options_sync`.

The public code generation API returns the FMI metadata and layered standard
manifest. The package builder links the component with its Rust runtime.

Read `rumoca targets` as a capability summary for the installed build.
Level 0 means experimental and 2 means validated for the declared profile.
A feature marked `scalar` is lowered to scalar operations. An `unknown`
entry gives no guarantee. The compiler still checks the particular model.
For example, `rust-fixed-ode` supports some events but rejects linear solves.
A readiness level does not certify standards conformance or numerical
validity for arbitrary inputs.

## Rendering a Target

```bash
rumoca compile examples/models/SympyDecay.mo \
  --model SympyDecay \
  --target c-ode \
  --output /tmp/decay_c_ode
```

Run from the repository root. For this model `c-ode` writes
`SympyDecay_ode.c` and `SympyDecay_ode.h` into the output directory.
A raw template can write a single file. Check the C return status before
using the output. A reported helper failure leaves the derivative buffer
unchanged. Plain scalar operations can still overflow without reporting
a helper error.

Give each model and target its own `--output` directory outside the source
directory. For example, `flat-modelica` writes both `A.B` and `A_B` as
`A_B_flat.mo`. Even dots inside quoted names become underscores. With
explicit `--model` selections, the CLI refuses to overwrite the first
model’s file. If you omit `--model`, rebuilding the same source into the
same directory can replace its previous output. Load the two exports
separately because their classes can have the same name.

## Differentiate the same equation in Python

[Run the worked example](https://github.com/CogniPilot/rumoca/blob/main/examples/codegen/README.md)
or use the [Python API](../tools/python.md#live-symbolic-export).
For `SympyDecay` the equation is `der(x) = -k*x`. At `x = 3` and `k = 0.5`
the rate is −1.5. The partial derivative of that rate with respect to `k`
is −3 with `x` held fixed. Differentiating a final state after integration
answers a different question.

- `jax-ode` writes `SympyDecay_jax_ode.py` **and** `SympyDecay_jax_abi.json`.
  Keep both from the same render. The receipt describes the calling
  convention, without identifying the model or authenticating the module.
  With `array-v1`, `rhs(t, x, u, p)` returns an array. With
  `checked-status-v1` it returns `(error, xdot)` because a linear solve may
  fail. For either convention, call `rhs_checked` under `jax.jit` and
  call `error.throw()` on the host before reading the derivative.
- `casadi-ode` writes `SympyDecay_casadi_ode.py`. For this equation `rhs`
  is a CasADi function you can differentiate. A model requiring a supported
  affine algebraic projection instead exposes a numeric wrapper that solves
  for the algebraic values on each call.

Use the generated `STATE_NAMES`, `INPUT_NAMES` and `PARAM_NAMES` to order
the vectors. An empty input vector is still an argument. Check the domain
of the model at the points you evaluate. Successful rendering or a clear
linear-solve status cannot establish that every scalar operation or
derivative is finite.

## The rust-fixed-ode Event Runtime

- `Simulator` advances the model by fixed communication steps with events:
  `Simulator::new(method, location, settings, t0, y, p)`, `initialize()` (the initial
  event), then `do_step(h)`, which lands exactly on `t + h` and returns the
  number of events it applied. `do_step_to(end)` lands exactly on `end`; a
  fixed-step host that passes `t0 + n * h` keeps clock ticks on its step ends,
  where repeated `do_step(h)` sums rounding into `time()`. Inputs and tunable
  parameters are written through `p_mut()` between steps.
- `typed` names the slots: records `Parameters`, `Inputs`, `States`,
  `Outputs` and `Discretes` with one field per model variable of that role
  (dots become underscores, Rust keywords get `r#`, arrays are row-major
  `[f64; N]`, Integers and Booleans are `f64`), documented with its
  description. Constants and algebraic variables are not fields. Each record
  has `read(&slots)` and `write(&self, &mut slots)` over `State` or
  `Parameters`; `Parameters::default()` reads `DEFAULT_P`, the others default
  to zero. Names with no Rust spelling (`self`, quoted identifiers) and two
  names spelling one field are refused.
- `typed::Model` wraps `Simulator`: `Model::new(&parameters)` (RK4,
  `Bracketed`, default settings) or `Model::with(method, location, settings,
  &parameters)` runs `init_params`, `init_state` and the initial event with
  zero inputs at time 0; `step(&inputs, dt, substeps)` holds the inputs over
  `substeps` equal steps and refreshes algebraics; `states()`, `outputs()`,
  `discretes()`, `time()`, `simulator()` and `simulator_mut()` read it.
  `init_state` writes only starts computed from parameters: other states
  start at 0, so a literal `start` is not applied. For example, the typed
  wrapper starts `SympyDecay` at zero. To reproduce the CLI trajectory,
  pass `[1.0]` as the state to `Simulator::new` and call `initialize()`.
  With RK4 and 100 steps of 0.01 s, expect `x(1) ≈ 0.60653`.
- `Method` is `Euler`, `Heun`, or `Rk4`. A step is clipped to land on every
  time event (static instants and `sample` clock ticks). A time event within
  the time-match tolerance of the step end applies at the end, so ulp-level
  rounding in `time() + h` adds no sliver step.
- `EventLocation` decides where a state event found at a step end is applied:
  `StepEnd` (no extra evaluations, up to one step late), `Secant` (at most
  `settings.secant_trials` refinements on the step's cubic Hermite interpolant), or
  `Bracketed` (refined to the roundoff of the step). Located events land past
  the crossing, then the rest of the step is integrated.
- The model's facts (roots, relation memories, pre lanes, discrete rows, the
  issued event iteration schedule) are generated; the event algorithm is
  the hand-written `events.rs`, copied in unchanged. It applies the same
  event rules as the FMI C target, and finds where a state event crosses
  zero with a copy of `rumoca-ir-solve`'s `RootBracket` search, including its
  `evaluation_bound`.
- `derivative_rhs_into` and `Simulator::do_step` perform no heap allocation.

Events cover everything the compiler's scalar event profile admits, as the
FMI C component executes it: relation memory and its mode search, pre lanes,
discrete and guarded rows, pulses, observation rows, clocks and static time
events, discrete-valued inputs, error- and warning-level assertions, and the
location plan's sliding modes. Discrete rows whose `pre` is held for a pass
(`Fixed`, as stick-slip state machines lower) run; rows that read `pre` at
the event entry in every pass (`EventEntry`) are refused. The profile itself
refuses delays, `terminate`, dynamic time events, structured updates, event
transactions and reads of `initial()` outside a checked relation region.
Assertions raised inside called functions, and user-function calls the
compiler does not inline into event rows (roots, `when` bodies, `reinit`,
assertions), are refused here.

A `reinit` is copied into its state at the end of each event pass, so it
reads the state's left limit (MLS 8.3.6). After a static time event the model
reads `time` at the instant's right limit. Static instants and clock ticks are
fixed when the module is generated, from the parameters' values then; writing
a parameter that sets one does not move it.

The target does not implement linear solves, initialization residuals,
residual equations, or callbacks. More than `settings.max_events_per_step` state events in
one step (Zeno behaviour) end in `SimError::TooManyEvents`. A crossing that leaves
and returns within one step is not seen. Unsupported input is rejected before
source is written.

The module needs Rust 1.86 or later. The event iteration keeps about twenty
copies of `State` and `Parameters` on the stack, about 160 bytes per slot of
`Y_LEN + P_LEN`; size the calling thread's stack for large models.

### Including a model with `rumoca_macros::model!`

The `rumoca-macros` crate declares a model's module in one line, with no
`build.rs`:

```toml
[dependencies]
rumoca-macros = { git = "https://github.com/CogniPilot/rumoca", rev = "…" }
```

```rust
rumoca_macros::model!(pub mod plant = "models/Plant.mo");

let mut model = plant::Model::new(&plant::Parameters::default())?;
model.step(&plant::Inputs { u: 1.0 }, 1e-3, 1)?;
```

The module holds the `typed` API and `SimError`; the whole rendered module is
`plant::raw`. The path is relative to the crate's manifest and the model is
the file stem. The macro runs the executable named by `RUMOCA` (else `rumoca`
on `PATH`) when the crate builds, caches renders in the system temp
directory, and rebuilds when the `.mo` file or the executable changes. Files
loaded from library source roots are not tracked; use the `build.rs` recipe
below for models that load libraries.

### Generating rust-fixed-ode from `build.rs`

A crate can render the module at build time with a prebuilt `rumoca`. Cargo
rescans a `rerun-if-changed` directory recursively, so naming the model
directory, every source root and the executable rebuilds exactly when one of
them changes. The module starts with inner attributes, which `include!`
rejects, so `build.rs` also writes a `#[path]` declaration for it:

```rust
// build.rs
use std::{env, fs, path::PathBuf, process::Command};

fn main() {
    let rumoca = PathBuf::from(env::var_os("RUMOCA").expect("set RUMOCA"));
    let out = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    println!("cargo:rerun-if-env-changed=RUMOCA");
    println!("cargo:rerun-if-env-changed=MODELICAPATH");
    println!("cargo:rerun-if-changed={}", rumoca.display());
    println!("cargo:rerun-if-changed=models");
    // Also one rerun-if-changed per --source-root or MODELICAPATH entry.
    let status = Command::new(&rumoca)
        .args(["compile", "models/Plant.mo", "--model", "Plant"])
        .args(["--target", "rust-fixed-ode", "--output"])
        .arg(&out)
        .status()
        .unwrap();
    assert!(status.success());
    let module = out.join("Plant_fixed_ode.rs");
    fs::write(
        out.join("plant.rs"),
        format!("#[allow(clippy::all, unused_parens)]\n#[path = {module:?}]\npub mod plant;\n"),
    )
    .unwrap();
}
```

```rust
// lib.rs
include!(concat!(env!("OUT_DIR"), "/plant.rs"));
pub use plant::typed::{Inputs, Model, Parameters, States};
```

## Codegen Scenarios

The following scenarios use `task = "codegen"`. Pass a path below to
`session.run_scenario(path)` in the [Python API](../tools/python.md).
Paths inside the file resolve relative to the scenario. Output goes to
`examples/codegen/gen/` (ignored by Git). The CLI equivalent uses
`rumoca compile --target`. `rumoca sim check` expects a simulation scenario
with a `[sim]` table.

- `examples/codegen/rumoca-scenario.sympy_decay_jax_ode.toml` — JAX RHS and ABI receipt
- `examples/codegen/rumoca-scenario.sympy_decay_c_ode.toml` — checked ODE RHS C target
- `examples/codegen/rumoca-scenario.sympy_decay_checked_dae_report.toml` —
  custom checked-DAE report target
- `examples/codegen/rumoca-scenario.sympy_decay_custom_checked_variables.toml`
  — raw checked-DAE Jinja template

## IR Dumps vs Targets

If what you want is to *see* a compiler stage rather than generate project
code, use `--emit` instead of a target — see
[Inspecting and Debugging Models](../simulation/inspect.md).

### Callable WGSL for algebraic models

The WASM compiler with the `native-assignments` feature exports
`prepare_gpu_value_function(source, model_name)`. For supported stateless
Real models it returns JSON containing the WGSL source for
`rumoca_evaluate(p, time)`, the variable layout, parameter defaults and
compiler provenance. The caller supplies its own compute entry point, bindings
and dispatch. Use the P and Y **element indices** from the variable layout to
pack inputs and read results. WGSL values are f32, including time. The native
solver's byte offsets describe f64 storage.

Preparation requires a compiler-issued direct-assignment schedule with dense
targets. Unsupported models produce an error at preparation.
