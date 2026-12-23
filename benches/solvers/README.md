# Solver work–precision benchmark

The two-state stiff transient and harmonic oscillator have analytical solutions.
Both implementations stop at 0.001, 0.01, 0.1, 1, 5, and 10 seconds. The report's
error is the maximum absolute error over both state components and all six
checkpoints. Compare methods at the same measured error across the tolerance
sweep. Requested tolerances alone can yield different trajectory errors.

Build the Modelica methods with a Rumoca binary and a C11 compiler. Build the
comparison executable in the workspace with the pinned Diffsol version.

```bash
benches/solvers/build-step-bench.sh Stiff /tmp/solver-stiff
benches/solvers/build-step-bench.sh Oscillator /tmp/solver-oscillator
cargo build --release -p rumoca-solver-diffsol --example solver_bench
python3 benches/solvers/compare_steps.py \
  --stiff /tmp/solver-stiff/step_bench \
  --oscillator /tmp/solver-oscillator/step_bench \
  --diffsol target/release/examples/solver_bench
```

The Modelica steps are compiled to C. The driver retains accepted history and
calls the generated solver functions. Diffsol uses its dense Faer LU for the
implicit methods on these small systems. Both executables repeat each whole
solve in five timed samples after one warm-up. The output gives best and worst
sample times divided by the number of solves in a sample. Compilation, rendering,
and event localization are outside the measured interval.
