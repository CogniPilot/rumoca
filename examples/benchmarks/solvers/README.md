# Solver benchmarks

## Elementary math

[Compare Modelica kernels with libm, MPFR and Wasm](elementary/README.md)
using `cargo xtask verify solver-benchmark --elementary`.

## Linear algebra

Run the same comparison as CI with

```bash
cargo xtask verify solver-benchmark --linear-algebra --rounds 6
```

The command builds only the locked `linear-algebra` benchmark and its
dependencies. Faer and nalgebra live in the benchmark workspace. The
compiler, solver crates and xtask have no dependency on either library.

| Computation | References | Cases |
| --- | --- | --- |
| Dense LU | Faer and nalgebra | Square, cyclic pivots and unequal row scales |
| Sparse LU | Faer | Tridiagonal, pivoted band, arrowhead, grid and long-range couplings |
| Thin SVD | Faer and nalgebra | Square, tall and wide matrices with full and deficient rank |

Each implementation receives the same column-major coefficients. Sparse
solvers consume the same sorted coordinates and choose their own orderings.
nalgebra has no equivalent general sparse LU. A dense conversion would
measure a different workload. The SVD solves use a common absolute cutoff.
Their expected solutions lie in the row space, so the minimum-norm answer
is known even when infinitely many solutions fit the right-hand side.

Before timing, the driver checks fresh factors, changed values, restored
values and two right-hand sides. Each relative infinity-norm solution error
must be at most `1e-9`. Each infinity-norm residual, divided by
`||A|| ||x|| + ||b||`, must be at most `1e-10`. Failure or a nonfinite
answer stops the job. Timings are reported regardless of which solver wins.

The driver interleaves single-threaded runs and rotates the starting library
each round. It times sparse setup, factorization with alternating coefficient
sets, a solve using existing factors and a complete fresh solve separately.
The default is three rounds. Batch calibration chooses a common operation
count per case and phase. Use `--repeats N` to fix that count, or
`--rounds 1 --repeats 1` to smoke-test the driver.

Find `summary.md` and `report.json` in
`target/bench/solvers/linear-algebra/` or the CI artifact
`linear-algebra-benchmark`. The JSON includes the run environment, versions,
raw per-operation nanoseconds, medians and accuracy. Each speedup is the
reference median divided by Rumoca's median. The summary gives the median
across cases and the lowest ratio in each group.

## Integrator work–precision comparison

The two-state stiff transient and harmonic oscillator have analytical solutions.
Both implementations stop at 0.001, 0.01, 0.1, 1, 5, and 10 seconds. The report's
error is the maximum absolute error over all state components and all six
checkpoints. Compare methods at the same measured error across the tolerance
sweep. Requested tolerances alone can yield different trajectory errors.

Run the comparison from the repository root. It needs Bash, a C11 compiler,
ripgrep and Python 3. The command builds the Rumoca CLI in release mode unless
you supply an existing executable with `--rumoca PATH`.

```bash
cargo xtask verify solver-benchmark
cargo xtask verify solver-benchmark --rounds 1 --repeats 1 --tolerances 1e-6
cargo xtask verify solver-benchmark --rounds 11 --repeats 43
```

### How BDF scales with state count

```sh
cargo xtask verify solver-benchmark --bdf-sizes 2 8 32 128 --rounds 5 --repeats 3
```

This mode runs the production BDF plugin and Diffsol BDF directly. Each size
selects the number of interior nodes of the unit-interval heat equation with
zero boundary temperatures. At least two nodes are needed for distinct
slow and fast modes. The initial profile combines the slowest mode and
one tenth of the fastest. The analytic solution uses the eigenvalues of the
discrete stencil, so the checkpoint errors measure time integration alone.

Both runners call the same kernels generated from [HeatBench.mo](HeatBench.mo).
They share the initial values, analytic Jacobian products, and checkpoint
references, which are computed before timing. Both declare dense Jacobians.
The timings include solver setup, factorization and integration. A compiled
Modelica model may additionally use structural sparsity, algebraic projection,
and event handling. Read each state count separately before applying a
speed ratio to an application.

Regenerate the kernels with
`cargo run -p rumoca-sim --example numerics_codegen -- --write`.

### Reading the report

Only this benchmark builds the Diffsol reference. The workspace template and
lockfile live in `examples/benchmarks/solvers/diffsol`. The first comparison fetches
the pinned commit into the benchmark target directory. Each run applies the
feature gates in `optional-faer.patch` to a private snapshot before Cargo
resolves the nalgebra-only build. The patch leaves all integrator code intact.

The default sweep compares six methods against four references.
Tsitouras, TR-BDF2 and ESDIRK34 use their counterparts in Diffsol. The
Modelica BDF and NDF formulas and the production Rumoca BDF integrator
each run against Diffsol BDF. Dormand–Prince and Rosenbrock2 also report
absolute results. Use `--runtime PATH` to reuse an existing build of
`rumoca-bdf-benchmark`.

- `summary` gives the win count, comparable case count and median speedup for each method on each measure.
- `comparisons` pairs solves at equal requested tolerances.
- `work_precision` treats each tolerance as an absolute error budget. Each
  side independently selects the fastest configuration that meets the budget
  in every round.
  The report includes both actual errors and requested tolerances. If a
  side never met the budget its run and the speed ratio are `null`.
- `results` contains the individual measurements. A failed or invalid run
  appears in `failures` and the command exits unsuccessfully. An incomplete
  configuration contributes no timing ratio.

Speed ratios above one favor Rumoca. The driver retains accepted history and
calls the generated solver functions. Diffsol uses its dense nalgebra LU for
the implicit methods. Re-run both drivers before comparing with timings from
the previous backend. Both executables repeat each whole
solve in five timed samples after one warm-up. The output gives best and worst
sample times divided by the number of solves in a sample. Compilation, rendering,
and event localization are outside the measured interval.

By default the benchmark runs three rounds and reverses the order of the
methods between rounds. `--repeats` sets the number of solves in each timed
sample. `--rounds` sets the number of independent measurements at each
tolerance. Each ratio divides Diffsol's median best time by Rumoca's median
best time (`median_best_us`). The reported error is the largest across those
rounds. A single round gives a quick check. Use more rounds for close results.

Add `--julia julia` to the comparison command to include OrdinaryDiffEq's
Tsit5 using the repository's pinned `infra/julia` project. Install the project
dependencies once from the repository root.

```bash
julia --startup-file=no --project=infra/julia -e 'using Pkg; Pkg.instantiate()'
```

Julia uses the same initial step, exact solutions, and hard stops. Its default
error controller can pick different steps, so compare matched checkpoint error
across the tolerance sweep. Julia package loading and the warm-up solve are
outside its timed samples.

## Additive Runge–Kutta comparison

Build SUNDIALS at tag `v7.9.0` with a serial, double-precision static release
configuration including ARKODE. Build the Rumoca and upstream comparison
executable on Linux with the same C toolchain.

```bash
examples/benchmarks/solvers/build-ark-bench.sh /path/to/sundials /path/to/sundials-build /tmp/solver-ark
/tmp/solver-ark/ark_upstream 7 ARKODE_ARK436L2SA_ERK_6_3_4 ARKODE_ARK436L2SA_DIRK_6_3_4 1e-6 11
```

The arguments select the method by its one-based position in
`Rumoca.DifferentialEquations.SundialsARK`, its two upstream table names,
the shared requested tolerance and the number of timed solves. Each run
first checks 25 fixed-step endpoints against upstream ARKStep. It then
compares adaptive work and precision on the nonautonomous stiff transient
at the six checkpoints above. Both solvers use the exact implicit Jacobian.
Rumoca uses a componentwise maximum error and SUNDIALS uses its weighted
RMS error. Compare timings across the tolerance sweep at matched measured
trajectory errors.

## Reading the paired results

The two checkpoint errors and accepted-step counts accompany each
equal-tolerance ratio. The raw results also include methods without an
exact reference.

| Rumoca method | Diffsol comparison |
| --- | --- |
| Production BDF plugin | BDF with the NDF modification |
| Modelica BDF and NDF | BDF with the NDF modification |
| Modelica TR-BDF2 | TR-BDF2 |
| Modelica ESDIRK34 | ESDIRK34 |
| Modelica Tsitouras | Tsit45 |

The production plugin runs through the standalone ODE driver with an analytic
Jacobian. Its Rust runner and the reference use the same workload module.
The Modelica entries run through the generated C harness. Supply
`--runtime PATH` to reuse a built `rumoca-bdf-benchmark` executable.
