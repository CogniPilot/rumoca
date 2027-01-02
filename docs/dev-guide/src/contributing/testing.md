# Testing and Quality Gates

## The Verification Surface

Select a focused check while editing. From the repository root, use these
commands to exercise several checks together or select one stage.

| Command | Scope |
|---|---|
| `cargo xtask verify quick` | Lint, full MSL parity, pinned corpus, architecture and workspace tests |
| `cargo xtask verify full` | All quick stages plus examples, binaries, template runtimes, installed Python wheel and guide, coverage, docs, VS Code, browser/WASM and full-MSL editor checks |
| `cargo xtask verify lint` | Formatting, traversal policy, path case and Clippy |
| `cargo xtask verify workspace` | Workspace tests with MSL regressions. Python and WASM bindings have separate jobs. |
| `cargo xtask verify docs` | Documentation build (rustdoc + mdBook books) |
| `cargo xtask verify msl-parity` | MSL parity gate on its own |
| `cargo xtask verify corpus-pin` | Pinned real-model corpus: the RDD2 flight stack and the MSL canary roster |
| `cargo xtask verify embedded` | Size and precision budget for the embedded flight artifacts |
| `cargo xtask verify template-runtimes` | Opt-in execution tests for generated target code |

Editor surfaces have their own gates:

```bash
cargo xtask vscode test      # extension compile + tests
cargo xtask playground test  # wasm build + browser smoke tests
```

Use `cargo xtask playground test --part guide-tests` for the guide. Other
choices are `wasm-tests` and `smoke`. CI runs the three parts in parallel.

Both suites need external model libraries. The extra stages in `verify full`
also need tools such as `cargo-llvm-cov`, Node/npm, the WASM target and
the Python test environment. See [local prerequisites](https://github.com/CogniPilot/rumoca/blob/main/CONTRIBUTING.md#local-prerequisites)
and the [suite definition](https://github.com/CogniPilot/rumoca/blob/main/crates/xtask/src/verify_cmd.rs).
Neither command certifies a release.

### The pinned corpus

`verify corpus-pin` compiles the models in
`infra/verification/corpus-pin.json` and compares each one against the
behavior recorded there: the RDD2/Cubs2 flight stack out of the out-of-tree
`modelica_models` checkout, and the twenty-model MSL canary roster in
`infra/verification/msl-canary-20.json`. Every deviation is red in both
directions: a row pinned to compile that stops compiling, and equally a row
pinned to be refused that starts compiling, because the manifest is the
reviewed record of what the compiler accepts.

The numerical flight corpus is provisioned automatically from the immutable
revision and ZIP checksum in `infra/verification/corpus-dependencies.toml`.
Its cache under `target/verification/corpus-dependencies` is separate from the
compatibility CI checkout and the example CMM library. The gate verifies all
source bytes and the complete file inventory before launching workers.

An existing byte-identical checkout can instead be named at run time:

```bash
cargo xtask verify corpus-pin --models-root /path/to/modelica_models
# or, once per checkout:
mkdir -p target/verification
printf '{"models_root": "/path/to/modelica_models"}\n' > target/verification/corpus-config.json
```

A missing corpus is a hard failure with the headline
`corpus unmeasured: the pinned corpus is not on this machine`, never a skip:
a green run that compared nothing would report the corpus as correct.
An explicit argv/config root is authoritative: a wrong revision, edited source,
missing file or extra source file is refused rather than replaced by the cache.

#### What each row is judged on

A **simulate** row is judged on its pinned readings, and on whether those
readings can see the run at all. A row whose every pinned variable holds one
value over `[0, t_end]` is red as unobserved rather than green: a probe reads
the last sample at or before it, so a run truncated to its first sample would
reproduce every such pin exactly, and so would a compiler that stopped after
initialization. "Holds one value" is measured against the row's own
tolerances, so a pin whose tolerance swallows the whole travel does not count
as seeing it. When a model does nothing inside the corpus default window, the
row states a longer `t_end` and its `why` says why; the three clocked-signal
canaries run to 0.5 for that reason.

A **compile** row is judged on the artifacts it declares under
`expect.artifacts`, not on the exit status alone. Each one names a path
relative to the row's output directory, a `min_bytes` floor, and a kind:
`file` is checked for existence and size, `efmu-container` additionally has to
open as a zip carrying a non-empty `__content.xml` at its root. A compile row
that declares nothing is red for the same reason a simulate row that pins
nothing is.

Every row runs under a deadline derived from `runtime_budget_seconds`: a row's
even share of it with a wide multiplier, never below thirty seconds. A row
that outruns its deadline is killed and reported with the command that hung,
because this gate runs inside `verify quick` and a model that stops
terminating must cost one row rather than the developer loop. The deadline is
a hang catcher, not a performance assertion, so it sits far above the slowest
row the corpus has.

To move a pin, run with `--record`, diff the proposal it writes under
`target/verification/` against the manifest, and copy across only what you
have adjudicated. The gate never edits its own expectations, and it will not
propose a pin it would then call unobserved: a run that moves nothing yields
an empty proposal and a note telling you to choose other observables or raise
`t_end`.

### The embedded budget

`verify corpus-pin` proves the flight models still compile. `verify embedded`
proves the C that comes out still fits on the microcontroller it flies on.
Those are different failures: a projection change can keep every corpus row
green while doubling the scratch struct, or while letting a `double` back
into an inner loop.

Per row of `infra/verification/embedded-budget.json` the gate compiles the
model with the workspace compiler, cross-compiles every emitted `.c` at `-Os`
for Cortex-M7 hard float, and then enforces five things:

- **No warnings.** The generated C advertises warning-free compilation, so any
  output from the cross compiler fails the row.
- **A text ceiling**, on the Berkeley object text of every emitted
  translation unit summed: the first column of `arm-none-eabi-size`, code plus
  read-only data, everything that occupies flash.
- **A state ceiling**, on `sizeof(<Model>State)` for the target ABI, measured
  by a probe translation unit rather than computed.
- **No forbidden undefined symbol**: no allocator, no `__aeabi_d*` soft-float
  helper, no double-precision libm entry point where the `f` form was required.
- **A floating-point ceiling**, on the single-precision arithmetic
  instructions in those same objects, read from `arm-none-eabi-objdump -d`.
  The counted set is the products and fused products, the sums, and the divide
  and square root; moves, loads, stores, compares, conversions, sign flips,
  selections and roundings are traffic and are excluded. Bytes say whether the
  artifact fits, this says whether the step makes its rate. The set has one
  owner, `crates/xtask/src/verify_cmd/embedded/fp_ops.rs`, and a
  single-precision mnemonic in neither its counted nor its excluded list fails
  the row instead of being counted as free. An object that cannot be
  disassembled, or whose listing parses to no instruction at all, is a failed
  measurement rather than a count of zero.

Both roots are named on argv and neither has a fallback:

```bash
cargo xtask verify embedded \
  --models-root /path/to/modelica_models \
  --arm-toolchain /path/to/gcc-arm-embedded
```

`--models-root` is needed only for the flight-model rows. A row whose
`entry_root` is `repository` compiles a self-contained fixture checked into
this repository, against its own directory.

The toolchain root is the directory whose `bin/` holds `arm-none-eabi-gcc`,
`-size`, `-nm`, and `-objdump`. It is required rather than searched for on
`PATH` because a
size ceiling is a statement about one compiler: a run that quietly used a
different `arm-none-eabi-gcc` would compare its bytes against a ceiling
measured elsewhere and call the difference a regression.

A row that cannot be measured is a failure naming the row and the command,
never a skip, with the headline `embedded budget unmeasured: …` for a missing
toolchain or models root. `--only <id>` gates a single row.

Ceilings are fall-only in spirit. When size work lands, lower the ceiling in
the same change that lands the saving, so the saving cannot be quietly spent
again. Raising one is not forbidden but is never routine: it needs a reviewed
justification recorded in that row's `budget.measured.comment`, which is also
where the toolchain each ceiling was measured with is named. The floating-point
ceiling follows the same rule under a sharper deadline: when contraction work
lands, `fp_ops` comes down in the same change, so a later lowering that
reintroduces the arithmetic goes red at the gate rather than on the vehicle.

### The generator comparison

The `generator-comparison/discrete-process-covariance` row is the one CI runs
on every change, in the Linux test job, with the compiler that job built and
the exact cross toolchain the pins came from. Its fixture,
`infra/verification/fixtures/generator-comparison/`, is the 15-state process
covariance step of the navigation filter, copied call for call from the models
corpus, so the equations CasADi and SymForce were given cannot drift away from
it. On top of the five checks above the row carries two pins:

- **Binary32 parity.** `parity.c` feeds the emitted C 64 fixed input sets and
  writes every output's raw bytes; their SHA-256 must equal
  `parity.output_sha256`. The driver's own digest is pinned too, so new inputs
  are a visible change to the pin. Different bits fail the row: a smaller
  artifact that computes something else gains nothing.
- **The frozen comparison.** Each reference generator's sources were weighed
  once, under the profile its entry names, and their sizes are recorded beside
  the SHA-256 of what was weighed; the gate never installs or runs another
  generator. A reference marked `bound` is a size this artifact stays strictly
  below, or the row fails. One marked `target` is a size it is working toward:
  every run prints both sizes and their ratio, and the row's own ceiling keeps
  the artifact from growing. When a change reaches a target, the same change
  records it as `bound`, and the gate asks for that.

`code_bytes`, the `.text` sections alone, is recorded as a diagnostic; the
blocking measure is Berkeley object text, because read-only tables occupy
flash too. Runtime claims come only from cycle counts on the target, never
from these sizes.

## During Development

Plain Cargo works for tight loops:

```bash
cargo test -p rumoca-phase-dae
cargo test -p rumoca --test architecture_hardening_test --test suite_gates
```

When testing failure paths, assert the *specific* phase error you expect —
the codebase's expect-vs-error discipline exists so a passing test means
the right thing failed for the right reason.

## The MSL Quality Gate

The strongest regression net is the Modelica Standard Library gate: CI
compiles and simulates a large MSL model population and compares against
recorded baselines, blocking silent regressions in compile success,
simulation success, and trace parity. Details, baseline policy, and
promotion workflow: [MSL Quality Gate](../tooling/msl-quality-gate.md).

For compiler changes, report the focused suites and fixed 20-model canary
delta for the revision under review. Only a complete comparison can support
a full-cohort parity number. Follow [SPEC_0025](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0025_PR_REVIEW_PROCESS.md)
and [SPEC_0033](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0033_DEVELOPMENT_PROCESS.md)
for the required evidence.

## Coverage

With `cargo-llvm-cov` installed and a current `origin/main` reference,
collect data before requesting a report.

```bash
cargo xtask coverage run
cargo xtask coverage report
cargo xtask coverage gate --changed-since origin/main
```

The gate fails on every function your change adds that no test executes
(closures are exempt) and on a workspace line-coverage drop below the
committed baseline. `target/llvm-cov/coverage-gate.md` lists each new
untested function by `file:line`, and every coverage exemption the change
adds; SPEC_0025 §4 defines the one exemption and when it applies.

## Architecture Tests

Dependency boundaries from
[SPEC_0029](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0029_CRATE_BOUNDARIES.md)
are enforced by tests. If one fails on your change, the answer is a design
conversation (possibly a spec change) — not loosening the test.
