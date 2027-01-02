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

### Reading editor benchmark results

Run `cargo xtask verify lsp-msl-completion-timings --part editor` from the
repository root. It downloads the Modelica Standard Library if the cache is
incomplete. Add `--require-runtimes` to fail if VS Code smoke prerequisites
are missing. Check the runtime status before claiming host coverage.

For this invocation, open `attempt.json` in the printed `Timing Dir`.
An `incomplete` attempt may still be running or have been interrupted.
A `failed` attempt includes an error. A `budgetMiss` can exit successfully
because latency budgets are advisory. Inspect `warm-latency.json` in that
directory for the samples and thresholds.

Under `target/lsp-msl-benchmark`, `latest-attempt.json` points to the most
recently announced attempt. Only a `complete` run can replace
`lsp-msl-completion-report.json`. A first run that misses its budget
leaves no published report. Once a report exists, it can refer to a different
run from the latest attempt. Read it once and resolve its `runDirectory`
relative to the benchmark root, including when reading an unpacked CI
artifact. This Python example prints server times in milliseconds for the
cold, warm and edited completions. A browser-only run has no editor probes.

```python
import json
from pathlib import Path

root = Path("target/lsp-msl-benchmark")
report = json.loads((root / "lsp-msl-completion-report.json").read_bytes())
run = root / report["runDirectory"]
for probe in report["probeResults"]:
    path = run / (probe["probeName"] + ".jsonl")
    cold, warm, edited = map(json.loads, path.read_bytes().splitlines())
    print(probe["probeName"], cold["totalMs"], warm["totalMs"], edited["totalMs"])
```

Older reports lack `runDirectory`. Their JSONL files sit directly under the
benchmark root and may have been overwritten independently. Rerun for a
matched set. Never substitute a leftover root file for a missing run file.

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
  selections and roundings are traffic and are excluded. A loop contributes
  one copy of its body regardless of its trip count. Only a timing measurement
  on the target can establish the step rate. The set has one owner, `crates/xtask/src/verify_cmd/embedded/fp_ops.rs`, and a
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

### Rebuild the reference generators

Run the complete live comparison on Linux x86-64 with GCC, G++, CPython 3.12,
and the unpacked Arm GNU Toolchain 15.2.Rel1. Use a fresh virtual environment
so all generators and Eigen come from the hash-locked wheels.

```bash
fixture=infra/verification/fixtures/generator-comparison
python3.12 -m venv target/generator-venv
source target/generator-venv/bin/activate
python -m pip install --only-binary=:all: --require-hashes -r "$fixture/requirements.txt"
cargo xtask verify generator-comparison --arm-toolchain /path/to/arm-gnu-toolchain
```

The command prints the path to a new `report.json` under
`target/verification/generator-comparison/`. Use `--output PATH` to select a
new directory or `--rumoca-binary PATH` to measure a specific CLI. The default
run requires all five kernels. A missing dependency or failed build exits
nonzero. The nightly and manual **Embedded generator comparison** workflow
uploads the report, exact commands, generated sources, binaries, stack usage,
raw output bytes and timing samples. The Linux binaries job runs
`--smoke` on each change, comparing Rumoca with independent bounded C99 using
only the Python standard library. Both runs enforce the Rumoca object flash
and total instance RAM ceilings. The existing frozen comparison gate still
runs separately under its historical flags.

All covariance kernels use the original `parity.c` input stream. The two CasADi 3.7.2
forms and SymForce 0.12.0 with Eigen 3.4.1 use the same equations as the
Modelica fixture. The C99 loop is an independent implementation. Every
kernel uses binary32 with `-Os -ffp-contract=off -fno-fast-math`. SymForce
instantiates C++17 with `float`. The other units use C99. The pinned Arm
runtime's float-to-integer helper uses binary64 internally. Code generation
and symbolic simplification can change operation order. The comparison
requires all 14,400 outputs to be finite. Rumoca, the C loop and MX must
match the pinned bytes exactly. The benchmark allows reordered operations
in SX and SymForce. For each of the 64 matrices it checks that the largest
absolute error is at most eight binary32 epsilons (8 × 2⁻²³) times the
largest absolute Rumoca result in that matrix, with a scale floor of 2⁻¹²⁶.
This fixture-specific regression limit allows roundoff, including near
zero. The report retains bit mismatch counts and maximum, scaled and RMS
errors. Passing this screen gives no bound on other inputs. The fixture
has no derivative output.

Start with `summary.txt` for the linked footprint, RAM estimate, timing
distribution and error counts. Consult `report.json` for the individual
measurements, assumptions, limits and provenance.

- **Flash** counts Berkeley text plus the initialized data load image. The
  object sum covers all emitted implementation units. The linked step ELF
  uses section garbage collection. Its flash breaks down into `.text`
  (including inline literal pools), `.rodata`, other read-only sections such
  as unwind tables, and initialized data. It omits lifecycle entry points,
  the driver, startup runtime, board image and inter-section padding.
- **RAM** sums persistent non-I/O instance bytes (including padding), I/O,
  scratch, pointer arrays, linked data and BSS. These buffers are counted
  once. Rumoca's reported instance size already includes I/O and scratch.
  The other kernels use caller arrays. The linked symbol check rejects
  allocation calls such as `malloc` and C++ `operator new`. A symbol check
  alone cannot rule out a custom allocator.
- **Stack** shows the largest single GCC `.su` entry across the compiled
  implementation units, including functions the linker removed. The
  conservative call-chain bound sums every static frame once and assumes
  complete compiler records, no recursion, reentry or interrupts, and no
  caller frames. The harness adds the reviewed frames for imported Arm
  routines once each and saves the disassembly. It checks the instruction
  bytes against the reviewed builds of `memcpy` (0 B), `memset` (12 B),
  `__aeabi_f2lz` (8 B) and its callee `__aeabi_f2ulz` (0 B). Changed
  routines, uncovered helpers or dynamic frames leave the bound unknown.
  The RAM bound adds this stack estimate to non-stack storage.
  Measured peak RAM, stack watermark and target cycles remain unavailable.
- **Timing** uses one warm-up and 128 timed calls per input. The minimum,
  median, nearest-rank p95 and maximum cover 8,192 individual host wall
  and process CPU observations. Timer overhead is included. Input preparation
  and row/column conversion are outside the timer. Code generation includes
  front-end or Python library startup and wrapper preparation. Compilation
  and Arm linking have separate wall times. Timing is informational.
  Target speed requires measurements on the deployment hardware.
- **Fault behavior** is characterized separately on the host. A nonzero
  status fails a normal run. One extra case injects NaN into the first A
  element and records status and the number of non-finite outputs. The loop
  implementation and SymForce have no status channel. The probe characterizes
  one fault and cannot establish general fault coverage.

The live benchmark never writes the historical budget. The 2026-12-15
figures of 4,452 B for Rumoca, 3,843 B for MX, 572,369 B for SX and 647,356 B
for SymForce refer to the original object files. The current comparison
uses stricter contraction flags and regenerates its own source files.
Use its per-run source hashes, Solve digest, git revision, dirty-tree flag
and compiler identities when comparing two runs.

### Cortex-M7 cross-build and optional functional replay

The Linux job targets `arm-none-eabi` with Arm GNU 15.2.Rel1 and
`-mcpu=cortex-m7 -mfpu=fpv5-d16 -mfloat-abi=hard`. Each `step.map` is
checked against the linked `step.elf` and hashed in the report. These
are reachable step sections, excluding reset, startup and driver code.

For a functional check, install QEMU with the
[Arm MPS2 AN500 model](https://www.qemu.org/docs/master/system/arm/mps2.html)
and run the following after a successful full or smoke comparison. Use only
trusted, locally generated inputs because this test enables semihosting.
QEMU 10.0.13 was used for development.

```bash
python3 infra/verification/fixtures/generator-comparison/m7_smoke.py \
  --arm-toolchain /path/to/arm-gnu-toolchain --output /path/to/comparison
```

This relinks the same Arm objects into a separate emulator image for each
kernel, executes `parity.c` and compares every byte against that kernel's
validated host stream. Check the exit code and `emulation.json`. This tests
the emulated CPU and floating-point ABI. It supplies no silicon timing or
STM32 peripheral evidence. Never use this test image on a physical board.

For optional dynamic instruction and data events, add
`--tcg-header /path/to/qemu-plugin.h` to the same command. Use the
[QEMU 10.0.0 plugin header](https://raw.githubusercontent.com/qemu/qemu/v10.0.0/include/qemu/qemu-plugin.h)
with SHA-256 `ceca12f3ba448340b38223617b1c66d7b92e0e0d78687d1e108c42287542836e`,
plugin-enabled system emulation and GLib development headers discoverable
via `pkg-config`. The diagnostic counts dispatch and successful data callbacks
between the entry point and return to its caller, including nested helpers.
It excludes startup and driver I/O. Callback counts cannot establish
physical bus accesses, hardware instruction retirement, cycle counts or latency.

### Optional hardware measurements

Use an isolated, dedicated runner and a confirmed
[NUCLEO-H743ZI2 (MB1364)](https://www.st.com/resource/en/user_manual/um2407-stm32h7-nucleo144-board-stmicroelectronics.pdf).
Keep this outside the public PR jobs. Require explicit approval for the
specific board, serial number and image before any programming operation.

1. Pin the board support package, startup and linker script. Record the
   compiler, commit, object hashes, MCU revision, measured clock, memory
   placement, flash wait states, cache settings, interrupt policy, and FPU
   rounding and flush modes. Use the same settings for each kernel.
2. Link the Arm objects with the board startup and one driver per kernel.
   Verify all 64 cases before measuring. Use the existing driver layouts
   and move initialization, conversions and serial transport outside the
   timed region. Keep the firmware ELF and map separate from `step.elf`.
3. Enable and verify the DWT cycle counter. Measure an empty bracket and
   retain its overhead. Use barriers and a wrap-safe unsigned subtraction
   for intervals shorter than one counter period. Warm up once per case,
   then retain 128 individual call deltas per input and the status and
   output digest. Collect raw samples in RAM. Report min, median, p95 and
   max cycles and convert to time only using the recorded frequency.
4. Measure stack high water on a separate run using a bounded test stack.
   Account for startup and interrupt frames separately. Archive raw samples,
   board metadata, hashes, watermark and any faults as a separate board
   report. Keep host, emulator and hardware results in separate series.

[HILShare](https://github.com/hilshare) advertises a community
[compute-only action](https://github.com/hilshare/action) on a Nucleo-H753ZI
under Tock OS. Its advertised H753ZI runs at 400 MHz with I/D caches
enabled and a maximum process RAM allocation of 64,184 bytes. The 1 MiB
TAB upload cap does not guarantee enough app flash for even a single
large kernel. This is a possible future check for public kernels only.
Confirm current board access, sandbox limits, timer semantics and variability
before using any results. Keep that environment separate from bare-metal
H743 measurements. No upload or third-party workflow is enabled here.

### Choose a checked Rumoca implementation within a firmware budget

Use the resources left over after reserving space for startup code, interrupts,
other tasks and the caller. Set limits in **bytes**, including stack within
peak RAM. The examples below use the same Python environment and Arm tools
as the covariance run. Use `--smoke` to omit the reference generators except
C99. Each invocation needs a new output directory.

```bash
fixture=infra/verification/fixtures/generator-comparison
cargo xtask verify generator-comparison --arm-toolchain "$ARM_TOOLCHAIN_ROOT" \
  --limits "$fixture/workspace.toml" --output target/covariance
cargo xtask verify generator-comparison --arm-toolchain "$ARM_TOOLCHAIN_ROOT" \
  --battery current --limits "$fixture/small.toml" --output target/current
cargo xtask verify generator-comparison --arm-toolchain "$ARM_TOOLCHAIN_ROOT" \
  --battery voltage --limits "$fixture/voltage.toml" --output target/voltage
```

The two scalar examples isolate `currentDraw` and `terminalVoltage` from
`RumPakStd.Entities.Rdd2.Battery`. Their source and fixture hashes pin the
defaults and product order. For each, the driver checks 64 binary32 cases
including clipping, a separate NaN probe, an independent binary64 evaluation
(maximum absolute error 16 binary32 epsilons times full scale, 52.35 A or
16.8 V) and pinned bytes for Rumoca and independent C. Full comparisons add
CasADi MX/SX, SymForce and SymPy C99 with common subexpression elimination.
CasADi's small wrappers include pointer tables and work buffers on the stack.
Each host timing sample here is the mean of 256 calls, repeated 128 times
per input after one warmup. Percentiles describe batch means. Numerical
and memory checks gate CI. Timing remains diagnostic.

The optional limits file lists `objective` (flash, scratch, stack, ram or preference)
and four byte ceilings. The harness measures the two inline policies under
identical flags and adds a fixed-layout contraction candidate for covariance. It rejects output, fault or structured Algorithm Code
differences. See `scheduled/target/target.toml` in the result for a reusable
target. Its `[embedded_schedule]` declares the hardware/toolchain profile,
objective, ceilings and measured candidates. Each candidate binds its
`inline_policy` and optional `tile_contractions` setting to the checked Solve
digest and records the linked step
ELF hash, flash, scratch, nonstack RAM and inclusive stack bound. A target
can alternatively set top-level `inline_policy` and `tile_contractions` fields
to measure one policy. Explicit CLI policy flags conflict with an active schedule.

Before rendering, Rumoca rechecks the declared policies against this model,
rejects stale Solve digests and asks `rumoca-phase-schedule` to select the
lowest cost feasible plan. Ties follow declaration order. With
`objective = "preference"` the scheduler selects the first feasible candidate. The example
`--limits infra/verification/fixtures/generator-comparison/prefer-tiled.toml`
orders the tiled covariance candidate first within 5 KiB of flash. To
exercise fallback choose a limit between two measured costs and rank the
more expensive plan first. The ordering expresses an engineer’s
preference and makes no prediction about target execution time. Nonstack RAM
already includes scratch. An unknown bound cannot establish feasibility.
The compiler trusts the supplied cost profile. Only the cross-build can
verify its ELF and actual resource costs. The harness independently
rebuilds the selected step, checks its digest, ELF and footprint, and
prints per-limit headroom for every implementation. Other generators are
comparators and cannot be chosen by Rumoca. Refresh the observations after
changing the model, templates, flags, ABI, toolchain or memory mapping.

#### Replaying the workspace decision

CI uses `compact.toml` for covariance. It minimizes peak RAM under independent
4,096-byte linked flash, 9,580-byte scratch, 1,024-byte stack and 13,303-byte
peak RAM ceilings. These are fixture budgets, not general board capacities.
Run the smoke check from a clean checkout with the pinned Arm tools above.
Omit `--smoke` in the pinned comparison environment for all generators.

```sh
fixture=infra/verification/fixtures/generator-comparison
python3 -m unittest discover -s "$fixture"
cargo xtask verify generator-comparison --smoke --arm-toolchain "$ARM_TOOLCHAIN_ROOT" \
  --limits "$fixture/compact.toml" --output target/verification/compact
cargo test --locked -p rumoca-ir-solve --lib frame_
cargo test --locked -p rumoca --features template-runtime-tests --test suite_galec_fmu \
  -- galec_tiled_product galec_loop_step galec_solve_c_faults
```

1. Retain the checkout SHA, the emitted `report.json`, `commands.jsonl`,
   generated product and `scheduled/target/target.toml`. Check the source,
   compiler and fixture hashes. Match each C/H Solve digest to the selected
   candidate and use Modelica trace comments for the operation spans.
   A Solve digest identifies semantics. Physical storage may change without
   changing it. Rebuild and compare the C/H hashes, step ELF and map.
2. Inspect `resource_check.tiled.workspace_replay` and, for a selected tiled
   program, `resource_check.verified.workspace_replay`. Each root comment in
   the header contains a JSON witness. Program IDs use postorder within each
   owner. Operation clocks are depth-first and include nested regions.
   The independent Python check replays closed intervals, types, capacities
   and alias links from the header against the declared pools. This check
   trusts the issued read sets. It cannot establish source equivalence.
3. Review the Solve checks in `typed_program/program/print_layout/frame`.
   `discard` indexes unread private Real arrays. `uniform` names the scalar
   constant copied across the entire initial carry, even on a zero-trip
   loop. `handoff` names a same-shape prior carry with one remaining use
   as a seed and no capture. `result` maps a final private array result to
   its unique caller destination. Nested calls disable that last shortcut.
   Status and rollback storage stay separate. Pools lend a prefix only
   after the last inclusive reference. Leaves can share a call level.
   Setting `tile_contractions = false` without an active schedule keeps
   the ordinary frame layout.
4. Check `resource_check.assessment` for each remaining byte margin and
   `verified` for measured linked sizes and the inclusive stack estimate.
   Preserve finite output hashes, NaN probes, ordered arithmetic tests and
   fault/recovery results. Deployment still requires the application's
   caller, interrupt and reentry budgets, target measurements and separate
   assurance review. These checks provide no compiler verification or
   certification claim.

For covariance, `small.toml` (4 KiB flash, 16 KiB RAM, 1 KiB stack)
and `large.toml` (640 KiB flash, 16 KiB RAM, 8 KiB stack) illustrate
RAM-limited deployments. `infeasible.toml` exercises rejection. When no
Rumoca variant fits, expect a nonzero exit and inspect the saved margins.
No timing objective is available without calibrated target observations.
Inlining keeps tensor results and control-flow bodies as calls. It can
leave all variants byte-identical. Recheck safety and program-level RAM
on the actual firmware image before deployment.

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

### Bounded dense products

Set `tile_contractions = true` in an algorithm-block target or in one
`[[embedded_schedule.candidates]]` table. The default is false. This
experimental setting applies to whole products of local Real matrices,
including a transposed right operand. Both output extents must be positive
multiples of three. Each of nine independent sums starts at positive zero
and accumulates in original index order. Aliased destinations, unproved
shapes, partial tiles and other operand expressions keep the portable
lowering. The algorithm reference in a container remains structured.

With `--limits`, inspect `resource_check.tiled` and `resource_check.verified`
in the covariance report. The first records the opt-in candidate. The second
records the actual selected build. Compare their Solve and ELF digests to
the corresponding candidates. A smaller portable implementation can still
win even if the tiled version runs faster on the host. Do not use host
timing to predict a board deadline.
To rerun the witness comparison independently of the Rust renderer, start
from the repository root and point the script at the retained tiled result.

```sh
PYTHONPATH="$fixture" python3 - target/verification/compact/tiled <<'PY'
import json, pathlib, sys
import workspace_evidence
directory = pathlib.Path(sys.argv[1])
result = json.loads((directory / "result.json").read_text())
if workspace_evidence.replay(directory, result) != result["workspace_replay"]:
    sys.exit("workspace evidence differs from the measured result")
PY
```

### Compare primal and derivative outputs

Use the same Arm toolchain and locked Python environment as the covariance
comparison. The binaries CI job runs a dependency-free smoke comparison.
The scheduled generator comparison adds CasADi MX and SX and SymForce.

```sh
cargo xtask verify generator-comparison --ad --smoke \
  --arm-toolchain "$ARM_TOOLCHAIN_ROOT" --output target/verification/ad-smoke
cargo xtask verify generator-comparison --ad \
  --arm-toolchain "$ARM_TOOLCHAIN_ROOT" --output target/verification/ad-full
```

Choose fresh output directories. Inspect `report.json` for linked Arm flash,
caller storage, stack bounds, headroom, host time, hashes and per-output
errors. The workload evaluates a three-input, two-output bilinear map,
its 2 × 3 Jacobian, a directional derivative and a vector–Jacobian product
in **one** binary32 call. The Rumoca CLI first expands the differentiation
operators using `--emit-standard-modelica` and compiles that generated model
with `--target galec-production`. Its pullback contracts forward tangents.
The benchmark compares the mathematical results across implementations,
without requiring the same differentiation algorithm.

For this joint AD step the report retains the pre-link compiler frame
sum as `all_compiled_stack_bound_bytes`. It also records
`linked_stack_bound_bytes`, which is charged against the step budget
and used for the peak RAM estimate. A frame can be subtracted only for
a uniquely identified C function whose object section and size match
the linker's discarded input list and whose symbol is absent from the
linked image. Local, cloned or ambiguous functions and reviewed runtime
helpers remain charged. Inspect `discarded_compiler_frames` before
accepting the result. Missing proof leaves the full charge in place.
The bound assumes complete static frame records, no recursion, reentry or
interrupts. It covers the linked step only. Budget initialization, other
entry points and caller or interrupt stacks separately. Covariance and
scalar reports continue using the sum before section garbage collection.

Check the independent analytic C and Python results on 64 finite inputs.
Review the exceptional case separately. An unsimplified zero times NaN can
propagate into extra derivatives without setting a signal. Recovery on the
next input cannot establish rollback on a signaled step. The harness gates
finite errors and resource ceilings and records the observed fault behavior.
Its host measurements cover the combined call. No silicon timing is inferred.

Full `--ad` comparisons also rerun the verified binaries in ten rounds.
Each implementation occupies every position twice, once per direction.
The harness uses one allowed logical CPU on Linux, verifies all 13 outputs,
the probe and status against the individual run on every repetition, and
keeps each raw `round-*.txt` with its digest. Compare the paired median
ratios in `report.json` under `rotation.paired_rumoca_over_peer`.
A value above one means Rumoca took longer. Each host observation covers
256 invocations after warmup with input copies and output collection
outside the wall clock. The process CPU interval includes the two wall
clock reads. Timings have no pass threshold. The exported instance ABI and
the independent array wrappers differ, so timings cover the deployed call
overhead as well as arithmetic. The finite comparison includes both error
versus analytic C and separate binary64 oracle errors. Review each
implementation's prescribed nonfinite response independently.

For the opt-in shared schedule, rerun the full command with
`--ad --share-calls` and a fresh `target/verification/ad-shared` directory.
CI runs both schedules and checks the exact representative list. The two
reports should name identical input bytes. Use the following strict replay.

```sh
python3 infra/verification/fixtures/generator-comparison/ad_special.py \
  target/verification/ad-full target/verification/ad-shared \
  --extended --output target/verification/ad-exceptions
```

The default replay fails on any changed bit, including a quiet NaN sign
or payload. CI uses `--class-only` for this experimental comparison. It
requires equal quiet NaN locations, exact other bits including infinities
and signed zeros, zero status and exact recovery. The JSON retains the
strict verdict separately. Differing NaN representations remain a release
review item for targets requiring exact payload propagation. Neither replay
is a proof about arbitrary inputs.

`--inline-policy all` on the executable projection requests static sharing.
The separate call-bearing Solve block remains available for replay. For
small stateless Real helpers the Solve lowering checks each immutable input
cell, static coordinate and statement. It shares only equal ordered DAG
nodes, never drops zero products, and issues the original plan on refusal.
The AD fixture reuses three basis evaluations for its pullback. The JVP
keeps its own seed. This schedule makes no reverse-mode selection or hardware
optimality claim. No GPU execution or silicon timing is implied.

For Cortex-M7 functional replay use a trusted local `--ad` output directory,
a new destination and QEMU configured as in the covariance instructions.
Add `--tcg-header /path/to/qemu-plugin.h` for guest event counts.

```sh
python3 infra/verification/fixtures/generator-comparison/m7_ad.py \
  --comparison "$ad" --output "$fresh" --arm-toolchain "$ARM_TOOLCHAIN_ROOT"
```

This relinks the measured Arm objects into a separate harness. It checks
the finite bytes and probe including immediate zero recovery. NaN payloads
are outside the contract. Dispatches and memory callbacks describe the
emulated call including helpers. They give no cycles or board latency.

### Schedule connected product sites

Run the Linux binaries CI check locally with Python 3.11+, GCC and GNU binutils.
Use a fresh output directory. The command builds the compiler unless given
`--rumoca-binary PATH`.

```sh
out=target/verification/product-graph
cargo xtask verify product-graph --output "$out"
cat "$out/report.md"
cargo test --locked -p rumoca-phase-schedule --lib measured::
```

Start with `report.md` for linked size, peak RAM, stack, fitted costs, actual
host timings and the cost of choosing a slower implementation. CI prints
this summary beside the independent Arm size checks. Here the budgets are
examples derived from the nine host probes. CI verifies the selection,
numerics, rejected inputs and deterministic artifact replay. Host time is
diagnostic. The Arm comparison owns the fixed firmware size limits.

Read **Frozen fits on unseen inputs** to compare the original `host` fit
with `host-balanced`. Both use the same nine host binaries, GCC `-Os`,
ordered binary32 arithmetic and training matrices. The balanced fit uses 18
blocks of nine fresh processes. Each schedule appears twice in every position
and follows every other schedule twice within blocks. Each process warms up
for 4,096 calls and clocks another 4,096 calls. The fit still uses one
median per assignment and estimates additive costs for the two sites.

Both compiler selections and rebuilds finish before trials on the fractional
and cancellation inputs. Each input repeats the balanced design. The C driver
checks ordered results and the harness checks all nine output values against
fixed expected values. In `report.json`, `input_validation` stores block order,
batch durations, median absolute deviations, rankings and ties. A gap is the
selected median minus the best observed median among all nine schedules.
Pair disagreements count strict order reversals. The report retains worse
results. Host noise, different sampling times, sample counts and process
lifetimes can affect the comparison. These trials test new inputs for one
fixed graph on one host. They cannot establish performance for other shapes,
toolchains or hardware.

For integration, copy the `galec-production` target and append the following
to its `target.toml`. Disable any other schedule or CLI emission overrides.

```toml
[product_graph]
mode = "probe"
# Omit choices for discovery. For two eligible sites, one possible request is
# choices = ["portable", "scalar"]
```

1. Compile with `rumoca compile`. The `RUMOCA_GRAPH` JSON diagnostic identifies
   the structured reference and executable Solve digests, ordered producer
   indices, shapes, transposition and eligibility at each DAE function and
   definition ordinal. Those ordinals are local to this compilation. Always
   bind them to the reference digest. The graph covers at most eight fixed,
   real matrix products across eligible straight-line helpers. A reachable
   specialization uses the same implementation at every call. Site numbers
   span helpers, while dependencies stay inside one helper. Zero denotes the
   first producer. Null denotes an external operand, including a dense
   argument. Refit costs when invocation counts change.
2. Probe assignments with the same binary32 arithmetic, target, compiler
   flags, inputs and runtime. `portable` keeps the structured contraction,
   `scalar` expands at most 128 statements per site, and `tiled` requires
   the bounded 3 by 3 proof. All graph probes enable the compact workspace,
   including all-portable. This differs from the default storage policy.
   They share a dense layout with no conversions. The generic planner
   can price explicit shared conversions for other layouts. Unscoped
   `--scalarize-policy cost-model` and `all` remain unsupported.
3. Inspect `$out/host/target/target.toml` for a complete optimize request.
   Provide positive site charges for each admitted variant. The example fits
   the additive model to the first 16 timed batches of each of the nine
   whole-step assignments. The remaining 15 batches per assignment test
   ranking on the same workload and host.
   It uses no interpolation between shapes. Record at least five rounded
   warmed whole-step samples in `observed_step_ns` per linked assignment.
   The hardware prediction check reports systematic deviations. Check
   the independent rebuild too. This split cannot demonstrate transfer to
   another shape, hardware target or session.
   Synthetic controls have explicitly artificial prices. The optional
   `host-mixed-*` rows show up to two different mixed winners using the
   actual fit at measured budget boundaries, when available.
4. Apply inclusive flash, scratch, stack and total RAM ceilings. Include the
   caller workspace once in nonstack RAM. Use a call-chain bound for stack.
   The layout dynamic program minimizes predicted serial time in fixed order.
   Flash and stack can depend on the entire linked assignment. The scheduler
   therefore replays each supplied assignment (at most 64), filters on its
   whole-program footprint and picks minimum predicted time, preferring the
   unconstrained winner on ties, then variant order. Missing rows limit the
   comparison to the linked subset and set `complete=false`. The search
   budget counts DP transitions and one transition per replayed site.
   Exhaustion or infeasibility fails before rendering. There is no search
   over graph covers or guarantee of minimum measured runtime.
5. Archive `report.json`, per-run `commands.jsonl`, compiler diagnostics,
   target manifests, map, stack reports and ELF files. Replay the chosen
   product on the intended platform. The CLI checks each Solve identity
   but accepts declared target costs and step hashes as input. The fixture
   independently hashes generated code, re-links, checks the resulting image
   and footprints, replays declared workspace intervals and compares outputs
   against an ordered C oracle. A new compiler, ABI, target or workload
   requires fresh evidence. The check cannot establish WCET, compiler
   correctness, MISRA conformance or eFMI conformance.

### Check what reaches a renderer

For a scheduled GALEC deployment, trace one product in this order.

1. `rumoca-phase-galec` discovers eligible definitions and emits checked
   alternatives from the same DAE. The identity includes the ordered site
   choices. `rumoca-phase-solve` refines the production and reference blocks.
   Each refinement owns its arithmetic profile, source identity, emission
   policy, and Solve-issued frames and call levels. The semantic digest alone
   cannot distinguish every storage policy.
2. The CLI adapter in `target_manifest/product_graph.rs` builds dense
   regions from the discovered dependencies. `rumoca-phase-schedule`
   owns the layout optimization and linked feasibility checks. The selected
   production and reference refinements go to the package renderer intact.
   Both renderers reject a policy or ordered choice list that differs from
   the issued refinement. The separate whole-program `embedded_schedule`
   path checks the final executable digest against the chosen row.
   Editor and WebAssembly source previews refuse manifests requiring either
   scheduler.
3. Solve's typed frame construction issues storage, conditional copy elision
   and redundant-store facts. The C renderer maps those indices to the
   serialized program and emits syntax, names and ABI declarations. Compare
   the emitted files and the linked result with the recorded schedule,
   including the workspace witness. A matching digest cannot authenticate
   caller-supplied measurements.

For standard FMI 3, trace the `fmi3` target through the FMI component and
Solve print plan. The plan now issues each real matrix product's dimensions
and column or dense kernel. The template spells the corresponding binary32
or binary64 ABI. Target compilers still control instruction selection.
This path has no calibrated product-graph adapter. Reusing the embedded
measurements would require matching the precision, call graph, resource
model and runtime, including the FMI instance and lifecycle.

```sh
cargo test --locked -p rumoca-ir-solve --lib pass_through
cargo test --locked -p rumoca-ir-solve --lib matrix_product_print_plan
cargo test --locked -p rumoca-phase-codegen --lib both_renderers_require
cargo test --locked -p rumoca-phase-codegen --lib matrix_product_sums
cargo test --locked -p rumoca --lib --features template-runtime-tests target_manifest::
```
