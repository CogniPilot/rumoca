# Solver work–precision benchmark

The two-state stiff transient and harmonic oscillator have analytical solutions.
Both implementations stop at 0.001, 0.01, 0.1, 1, 5, and 10 seconds. The report's
error is the maximum absolute error over both state components and all six
checkpoints. Compare methods at the same measured error across the tolerance
sweep. Requested tolerances alone can yield different trajectory errors.

Run the comparison from the repository root. It needs Bash, a C11 compiler,
ripgrep and Python 3. The command builds the Rumoca CLI in release mode unless
you supply an existing executable with `--rumoca PATH`.

```bash
cargo xtask verify solver-benchmark
cargo xtask verify solver-benchmark --repeats 1 --tolerances 1e-6
```

Only this benchmark builds the Diffsol reference. Its standalone Cargo
workspace and lockfile live in `benches/solvers/diffsol`. Its pinned Git
dependency is fetched on the first comparison. Ordinary Rumoca builds and
other xtask commands do not resolve that dependency.

The Modelica steps are compiled to C. The driver retains accepted history and
calls the generated solver functions. Diffsol uses its dense Faer LU for the
implicit methods on these small systems. Both executables repeat each whole
solve in five timed samples after one warm-up. The output gives best and worst
sample times divided by the number of solves in a sample. Compilation, rendering,
and event localization are outside the measured interval.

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
benches/solvers/build-ark-bench.sh /path/to/sundials /path/to/sundials-build /tmp/solver-ark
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
