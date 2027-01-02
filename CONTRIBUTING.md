# Contributing to Rumoca

Start with a small model and an expected result. A reproducible numerical
discrepancy, a clearer example or a focused regression test can each help.

## License and sign-off

Rumoca is licensed under the [Apache License 2.0](LICENSE). By contributing you
agree that your contribution is licensed under those terms, per section 5 of
that license: a contribution submitted for inclusion in the work is under the
Apache License 2.0 unless you state otherwise explicitly.

Every commit must carry a `Signed-off-by` line certifying the
[Developer Certificate of Origin 1.1](https://developercertificate.org/). Use
`git commit -s`, which adds the line for you from your configured name and
email. Both must be real; the sign-off is the certification that you have the
right to submit the work under the project's license.

Review every commit unique to your branch, including merges. After updating
your local view of the target branch, run this from the repository root
(replace `origin/main` if your PR targets another branch).

```sh
git log origin/main..HEAD --format='%h %s%n  %(trailers:key=Signed-off-by)'
```

An empty trailer line flags a missing sign-off. Review the identity and the
contribution itself. A Git signature (`-S`) and a DCO trailer (`-s`) serve
different purposes. Only the contributor can make their certification.

Do not add third-party code, generated output, or specification text to this
repository without recording its license. Vendored trees keep their upstream
license file in place and are listed in
[infra/licenses/THIRD_PARTY_NOTICES.md](infra/licenses/THIRD_PARTY_NOTICES.md); a new
runtime dependency shows up there on the next run of
`cargo xtask licenses`, and its license must be in the accepted list in
`infra/licenses/about.toml`. Adding a license to that list is a compliance
decision, not a build fix. `cargo xtask licenses --check` fails when the
committed file is stale; the command runs `cargo-about` when it is installed
and `nix run nixpkgs#cargo-about` otherwise.

## Setup

Work from the repository root with the [pinned Rust toolchain](rust-toolchain.toml).
See [Local prerequisites](#local-prerequisites) for optional environments.
Check that the compiler can read a self-contained example before fetching
additional Modelica libraries.

```sh
cargo run --locked -p rumoca -- compile examples/models/SympyDecay.mo --model SympyDecay --emit dae-mo
```

Look for a single rate equation equivalent to `der(x) = -k*x`.
The repository [Cargo alias](.cargo/config.toml) already provides `cargo xtask`.
To also use `xtask` directly, install the launcher once.

```bash
cargo xtask repo cli install
```

The installer adds shell completions for the detected shell and uses your Cargo bin directory.
If that directory is not already on `PATH`, `xtask` will print shell-specific fixups.

If you want `xtask` to write the persistent PATH update for you:

```bash
cargo xtask repo cli install --path
```

Then install the repo hooks:

```bash
cargo xtask repo hooks install
```

## Command Layout

The canonical top-level command groups are:

- `cargo xtask verify full` for the extended local verification suite
- `cargo xtask verify quick` for lint, MSL parity, the pinned corpus, architecture gates, and workspace tests
- `cargo xtask verify ...` for local and CI verification gates
- `cargo xtask verify solver-benchmark` for integrators or `cargo xtask verify solver-benchmark --linear-algebra` for [dense and sparse solver comparisons](examples/benchmarks/solvers/README.md)
- `cargo xtask verify neural-benchmark` for opt-in [neural network comparisons](examples/benchmarks/neural_networks/README.md), and `cargo xtask verify estimator-sources` for [native estimator fixtures](examples/benchmarks/estimation/README.md)
- `cargo xtask vscode ...` for VS Code extension workflows
- `cargo xtask playground ...` for browser playground workflows
- `cargo xtask python ...` for Python binding workflows
- `cargo xtask coverage ...` for coverage generation, reporting, and gating
- `cargo xtask repo ...` for hooks, completions, releases, graphs, policy helpers, and MSL reference-data maintenance

## Local Prerequisites

Rust-only workflows do not require Node/npm:

```bash
cargo build
cargo check
cargo test
cargo xtask --help
```

Nix is only a convenience wrapper: all canonical build and verification logic
remains in Cargo/xtask and works with equivalent Rust, native, and task-specific
packages installed through the host system. If you choose Nix, the default
`nix develop` shell contains only the pinned Rust and native build toolchain; it
does not build Rumoca. Select optional tools with a named shell:

```bash
nix develop .#wasm      # Node, Binaryen, wasm-pack
nix develop .#python    # Python, JAX/CasADi, maturin
nix develop .#julia     # Julia (Linux)
nix develop .#modelica  # OpenModelica (Linux)
nix develop .#fmi       # FMI validation/template tools
nix develop .#docs      # mdBook and docs WASM tools
nix develop .#full      # all optional development tools
```

Use the Python shell for [Python-based reference benchmarks](examples/benchmarks/README.md)
and run them through Cargo xtask.

Use `cargo run -p rumoca -- ...` while developing the compiler. Building the
store-native package remains an explicit `nix build .#rumoca` operation.

Package, playground, VS Code, and browser-asset workflows do require Node/npm.
CI and the Nix web shells use Node 22, so local package validation should use
Node 22 as well. Compiled WASM simulation requires WebAssembly multi-memory
support, which Node 20 does not provide:

```bash
node --version
npm --version
```

Commands that may install npm dependencies or run npm package builds include:

```bash
cargo xtask web build
cargo xtask playground test
cargo xtask vscode build
cargo xtask vscode package --target linux-x64
```

Cargo builds must remain Rust-only. If a selected package/web command reports a
missing `node` or `npm`, install Node 22 using your platform package manager,
Volta, nvm, or the official Node installer, then retry that command.

### Kani bounded verification

The [proof manifest](infra/verification/kani-proofs.json) lists the required
harnesses in `rumoca-solver` and `rumoca-ir-solve`. Each entry names a
kernel, assumptions, bounds and required coverage of cases. See
[compiler assurance](docs/dev-guide/src/architecture/assurance-evidence.md)
for how these checks relate to the draft [SPEC_0037](spec/SPEC_0037_FORMALLY_VERIFIED_COMPILER.md).

The official Linux flake pins Kani 0.67.0 and its matching Rust nightly in a
dedicated shell, leaving the ordinary development toolchain unchanged. Run the
required proof set with:

```bash
nix develop .#kani --command cargo xtask verify kani
```

The command rejects any other Kani version and runs the harnesses from
the checked-in `infra/verification/kani-proofs.json` manifest. Add a harness to that
manifest in the same change that makes it required; every entry MUST declare its
production kernel, symbolic inputs, enumeration barrier, counterexample meaning,
bounds, and a non-empty `assumptions` list (SPEC_0037) — the gate rejects
entries without one. GitHub CI runs this exact
gate with a bounded Linux job and uploads the versioned, per-harness result at
`target/verification/kani-summary.json`.

The gate verifies one Kani harness at a time. Cargo's
build jobs still use the repository's normal host-aware resource budget.

Ordinary `cargo test -p rumoca-solver` still runs the `proptest` fallbacks. A
green fallback is validation evidence, never proof evidence; only a successful
`cargo xtask verify kani` run under the pinned verifier is Kani proof evidence.

### Native FMI qualification tests

The fixed-guest and publication qualification tests in `rumoca` and
`rumoca-bind-wasm` need fixture configs under `target/verification/` and an
owned output namespace, so they run only on the qualification machine. They are
gated by `cfg(rumoca_qualification)`, not by a cargo feature, so that
`cargo test --all-features` in CI never selects them. Build the guest with the
`native-fmi-ls-build` feature and enable the cfg through the compiler flags:

```bash
RUSTFLAGS="--cfg rumoca_qualification" \
  cargo test -p rumoca-bind-wasm --features native-fmi-ls-build native_fmi_ls
```

## Common Commands

Typical local verification:

```bash
cargo xtask verify full
cargo xtask verify lint
cargo xtask verify workspace
cargo xtask verify quick
cargo xtask verify template-runtimes
```

`cargo xtask verify quick` runs lint, full MSL parity, the pinned real-model
corpus, architecture gates, and workspace tests. `cargo xtask verify full`
also runs examples, binary builds, template runtimes, installed-wheel and guide tests, full-MSL editor checks, coverage, documentation,
VS Code, browser/WASM gates and [Production Code verification](infra/verification/production-assurance.md).
Run `cargo xtask verify generated-c` to reproduce the C99 build, link and
inventory step. Public CI also tests the generator assessment ledger with
synthetic inputs. Guideline review and project acceptance remain separate.
Other full-suite prerequisites include `cargo-llvm-cov`, Node 22/npm for package/web
tasks, and the wasm Rust target/tooling. Both suites require the external
model libraries used by their corpus gates.
`cargo xtask verify template-runtimes` wraps
Cargo-native opt-in example-template execution checks such as
`cargo test -p rumoca --features template-runtime-tests --test suite_template_runtime backend_template_runtime_regression:: -- --nocapture`.

Pre-landing gate over a committed snapshot:

```bash
cargo xtask verify gate --rev <commit> --coverage
cargo xtask verify gate --worktree ../my-worktree --crates rumoca-solver xtask
```

`verify gate` extracts `git archive` of the revision (or of a worktree's
committed `HEAD`; uncommitted changes are not part of it) into
`<temp>/rumoca-gate/<rev>/snap` with its own Cargo target directory, links
`target/msl` and `target/fmi-conformance` from the repository, and runs CI's
blocking steps in order: `cargo fmt --check`, workspace clippy (without
`rumoca-phase-instantiate`), `verify lint`, the tests of every workspace crate
with the `rumoca/msl-sim-tests` regressions, as `verify workspace` runs them
(`commit_messages` is skipped, since a snapshot has no history), the
`rumoca-test-msl` harness unit tests (as `verify workspace` runs them on
Linux), rustdoc with warnings denied for workspace packages changed relative
to upstream `main`, and the template runtime tests. Use `--crates` to override
the rustdoc package list. The CasADi and JAX template targets need
Python packages a local shell may lack, so their failures are reported but
do not fail the gate. `--coverage` adds the coverage run, report, and gate
(it needs `cargo-llvm-cov`); the gate judges the revision's diff against its
merge base with upstream `main`, so fetch `main` first. A failing test fails
the coverage run, as it does in CI. The run stops at the first
failing step and prints `GATE_OK <rev> (<log>)` or `GATE_FAILED <rev> (<log>)`
with the failing step; the target directory is removed after a pass unless
`--keep` is given. The tools (FMPy, CMake, Java, `xmllint`) are taken from the
current `PATH`.

MSL parity sweeps on a shared host:

```bash
cargo xtask verify msl-parity --serialize --rerun-timeouts-alone 90 --results-dir target/msl/sweep
cargo xtask verify msl-parity diff target/msl/sweep/merged_band_table.json reference_band_table.json
```

`--serialize` holds a host-wide lock (`<temp>/rumoca-msl-parity.lock`) for the
whole run, so two sweeps never overlap on one machine. `--rerun-timeouts-alone
<secs>` reruns, after the sweep, every model that missed `high` because a wall
budget ran out, one model at a time with the given solver and per-phase
budgets, into `<results>/rerun/<model>`, and writes
`<results>/merged_band_table.json` with each rerun row replacing its sweep row.
`msl-parity diff <table> <reference>` prints the strict-high count (`high` with
no channel deviation) of both tables and the rows lost, gained, or otherwise
changed.

Watching CI after a landing (read-only; it never pushes):

```bash
cargo xtask ci watch <sha>
```

`ci watch` finds the runs of the commit on `main` through the `gh` CLI, waits
until they complete (`--interval-secs`, or `--once` to report the current
state), and prints each run's conclusion and the jobs that failed.

Editor validation:

```bash
cargo xtask vscode test
cargo xtask playground test
```

Extension packaging:

```bash
cargo xtask vscode build
cargo xtask vscode package --target linux-x64
```

MSL/reference maintenance:

```bash
cargo xtask verify msl-parity
cargo xtask repo msl omc-reference
cargo xtask repo msl flamegraph --model Modelica.Electrical.Digital.Examples.DFFREG --mode compile
cargo xtask repo msl promote-quality-baseline
```

Verification-surface classification:

- `cargo xtask verify workspace` includes the two required
  `rumoca/msl-sim-tests` MSL simulation regressions. It needs the pinned MSL
  tree at `target/msl/ModelicaStandardLibrary-4.1.0`, which the CI workspace
  job stages before running.
  On Linux it also runs the `rumoca-test-msl` harness unit tests (checked
  quality baseline, quality gate, selection, merge, and reporting). They read
  only checked-in inputs, never an ambient `target/msl/parity-config.json`
  from another run; only the two cohort drivers are skipped.
- `backend-stress-tests` is an opt-in 30-model diagnostic survey, not a
  correctness gate: it reports per-model failures and only requires one
  end-to-end comparison for each selected backend.
- `msl-external-tests` contains opt-in MSL corpus cross-checks for generated
  backends. Nightly CI surveys the checked C Solve and CasADi targets under the
  Nix development shell. FMI 2/3 packaging is intentionally absent until it is
  rebuilt against the checked kernel. `fmu_target_discovery` is a manual
  target-list maintenance workflow, not a pass/fail verification gate.

```bash
nix develop .#full --command cargo test --release -p rumoca-test-msl \
  --features backend-stress-tests --test backend_stress_test -- --nocapture
nix develop .#default --command cargo test --release -p rumoca-test-msl \
  --features msl-external-tests --test c_ode_msl_test -- --nocapture
```

Command discovery:

```bash
cargo xtask help
cargo xtask help verify
cargo xtask help repo msl
cargo xtask help repo cli install
```

## Nightly library comparison

The [Buildings dashboard](https://cognipilot.github.io/rumoca/library-report/)
shows where each example stopped and how closely the completed simulations
match OpenModelica (OMC). Select a failure or a trace band, then open a
model to copy its local command. The [nightly workflow](https://github.com/CogniPilot/rumoca/actions/workflows/nightly.yml)
also saves an offline `library-report` artifact with HTML, Markdown and JSON.

### Run it locally

Run from the repository root with `omc` on `PATH` and the standard build
tools installed. OMC compiles and executes code from the library, including
external functions. Use a trusted source or an isolated environment. A
complete run can take several hours.

```bash
cargo xtask verify library-survey run --jobs 3
```

Open `target/library-survey/Buildings_latest/report/index.html` during or
after the run. Each completed batch updates the report. After an interruption
run the same command with `--resume`. This reuses the model list, package
index and verified batches for the same Git commit and selection. Use a new
`--out` directory after changing the compiler or library inputs.

For one model, use its fully qualified name. This keeps the staged sources
and traces and prints their location.

```bash
cargo xtask verify library-survey run --model Buildings.Fluid.Sources.Examples.PropertySource_h
```

The command writes a report before returning an error for missing results or
a run without any trace comparison. For a single model that fails to compile,
read its phase and diagnostic in the report and inspect `task-0.log`.

### Read the results

The planner follows the development version of Buildings in
[OpenModelica’s test configuration](https://github.com/OpenModelica/OpenModelicaLibraryTesting/blob/master/configs/conf.json).
It snapshots the names and revision from the
[Buildings_latest report](https://libraries.openmodelica.org/branches/master/Buildings_latest/Buildings_latest.html).
Both compilers receive the same Buildings revision. OMC uses its own
ModelicaServices implementation and Rumoca uses the corresponding generic
implementation. See `plan/plan.json` and the per-batch `inputs.json` for
the recorded inputs.

- The compile target includes every named example that OMC built upstream.
- The simulation and high-parity targets include every example that OMC
  both built and simulated upstream. High parity requires the strict
  high band on at least 95% of those examples.
- Trace comparisons use fresh OMC simulations with Rumoca’s comparison
  settings. OMC’s separate checks against the library’s saved reference
  data do not determine the target. A failed local OMC run, missing trace
  or skipped comparison cannot count as high.

The full list includes upstream failures so readers can inspect both
compilers’ results. The report separates missing jobs from compiler errors.
These runs leave the MSL quality baseline unchanged.

The scheduled workflow tests `Buildings_latest`. For a manual run, enable
`library_survey` under **Nightly → Run workflow**. Runs on `main` publish to
the [library-reports branch](https://github.com/CogniPilot/rumoca/tree/library-reports).
The dashboard reads this branch independently of guide deployments.

## Parser Grammar Regeneration

The Modelica parser is generated from
`crates/rumoca-phase-parse/src/modelica.par`, and the GALEC parser is generated
from `crates/rumoca-phase-parse-galec/src/parse/galec.par`, by their phase-crate
build scripts. Generated Rust files are checked in beside each grammar so
parser changes are reviewable.

When changing the grammar or parser generator settings, regenerate and test
with:

```bash
cargo check -p rumoca-phase-parse
cargo test -p rumoca-phase-parse --test integration recovery_corpus --quiet
cargo check -p rumoca-phase-parse-galec
cargo test -p rumoca-phase-parse-galec --quiet
git diff -- crates/rumoca-phase-parse/src/generated
git diff -- crates/rumoca-phase-parse-galec/src/parse/generated
```

Each generated directory records a `grammar.stamp`: a content hash of the
grammar, the build script (generator settings) and the pinned `parol` release.
The build scripts regenerate only when that stamp no longer matches, never from
file modification times, so a machine whose `rustfmt` differs from the
maintainer's leaves the checked-in parsers untouched. After a grammar or
generator-setting change the build rewrites the parsers and the stamp; commit
both.

The workspace pins `parol` and `parol_runtime` to exact patch versions in
`Cargo.toml`. Do not loosen those pins with a grammar change; update the pin
intentionally and review the generated diff in the same change.

### Build output and cleanup

Build output may be deleted by the shared-machine prune when a checkout has been idle for a few days. The directories it may remove are listed in `.prune-paths` at the repository root. That includes `target/`, so results that commands write there (for example `--results-dir target/msl/sweep` or `target/verification/kani-summary.json`) are not kept. Copy any result you need into durable storage, or commit it. Add each new build-output directory to `.prune-paths` in the same change that creates it.

## Process

For compiler-affecting changes, follow:

- `spec/SPEC_0025_PR_REVIEW_PROCESS.md`
- `spec/README.md`

Project specifications live under [`spec/`](spec/).

## Practical Expectations

- Run the smallest verification gate that actually covers your change.
- Prefer `cargo xtask` commands over ad hoc local scripts so local and CI workflows stay aligned.
- Keep contributor-facing command examples in docs synchronized with the actual CLI.
- Include a PR size budget in the pull-request body:
  - production lines added/deleted,
  - test lines added/deleted,
  - net lines and file count,
  - public API item delta.
- If the PR has positive net lines, include a short cleanup/compression pass plan
  and explicit rationale for every new abstraction.
