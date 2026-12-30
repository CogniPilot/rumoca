# Elementary math benchmark

Run the comparison from the repository root with Rust, Node.js and Python 3.12.
The Python dependency is confined to the benchmark.

```sh
rustup target add wasm32-unknown-unknown
python3 -m venv target/elementary-env
. target/elementary-env/bin/activate
python3 -m pip install --only-binary=:all: gmpy2==2.2.1
cargo xtask verify solver-benchmark --elementary --rounds 7
```

The command writes `summary.md` and `results.json` to
`target/bench/solvers/elementary`. The JSON preserves individual timings, worst
inputs, examples of mismatches and tool versions. The build uses the workspace
lockfile. To refresh the generated kernels after editing [ElementaryBench.mo](ElementaryBench.mo),
run `cargo run -p rumoca-sim --example numerics_codegen -- --write --elementary`.
Use `--check` in place of `--write` to check for drift.

## Reading the results

- Modelica rows measure the generated binary64 `exp` and `hypot` candidates
  against the production `rumoca_core::real_math` implementation. Both are
  experimental. Production continues to use the pinned Rust `libm`.
- The libm rows compare the production function to the host standard library.
  The IEEE rows measure primitives such as square root against themselves
  as controls. Their ratios give an indication of timing noise.
- Each native timing uses 1,024 seeded in-domain inputs with the same bit
  patterns for both implementations. The order alternates after warmup.
  Speedup is the median paired ratio of reference time to candidate time.
  Report timings separately by machine and compiler. CI gates numerical
  results and always reports timings when samples are available.
- Accuracy also covers arbitrary encodings, signed zeros, subnormals, infinities,
  NaNs and targeted boundaries. [MPFR](https://www.mpfr.org/mpfr-current/mpfr.html) rounds directly to the
  target precision and exponent range. The exact count includes matched
  special cases. NaN payloads are ignored. A single unit in the last place
  (ULP) is the error limit for ordinary elementary results. The documented
  [binary64 tanh interval](https://docs.rs/libm/0.2.16/src/libm/math/tanh.rs.html)
  allows two ULP. IEEE primitives must match exactly.
- The Wasm build executes the same catalogue with no host imports. It must
  agree with native on every sample. Each Modelica candidate must also
  match the corresponding production result. A sampled match gives
  evidence of portability for these builds only. It cannot certify
  correct rounding over all possible inputs.

## Choosing a backend

[PR 1162](https://github.com/CogniPilot/rumoca/pull/1162) made reproducible
elementary results part of the execution contract. An error of one ULP at an
event comparison can change a branch. Keep a common scalar implementation
for constant evaluation and execution. For a proposed replacement, first
measure the fraction of exact results against MPFR, then check compatibility
with the shared implementation. An accuracy improvement that changes bits
still needs an explicit compatibility decision.

[The current exponential](https://docs.rs/libm/0.2.16/src/libm/math/exp.rs.html) reduces its argument by a split logarithm
of two. The Modelica candidate keeps the final correction separate to preserve
rounding through the addition of one. Scaling takes two products at extreme
exponents so that only the last product can underflow or overflow.
[The norm](https://docs.rs/libm/0.2.16/src/libm/math/hypot.rs.html) rescales
extremes before computing compensated squares. See the [upstream notice](LICENSE-libm.txt).

Hardware acceleration is promising for independent evaluations.

- [SLEEF](https://arxiv.org/pdf/2001.09258) describes vector range reduction and maintaining
  consistent results across lanes. Preserve the scalar evaluation order,
  including which products are fused, and test mixtures of exceptional
  and ordinary arguments so one lane cannot perturb its neighbours.
- [Arm SVE FEXPA](https://developer.arm.com/community/arm-community-blogs/b/servers-and-cloud-computing-blog/posts/accelerating-exponential-functions-on-arm-a-practical-introduction-to-fexpa) supplies part of the exponential reconstruction.
  A kernel still has to handle range reduction, approximation and boundary
  values. [CUDA's math documentation](https://docs.nvidia.com/cuda/cuda-programming-guide/05-appendices/mathematical-functions.html) describes how intrinsic
  selection and fast-math settings affect accuracy. Target each instruction
  set explicitly and verify the emitted program before enabling it.
- A [2026 vector study](https://arxiv.org/abs/2605.15547) reports gains for
  correctly rounded single-precision functions. Binary64, short scalar solver
  calls and Wasm need their own measurements. [CORE-MATH](https://core-math.gitlabpages.inria.fr/) and
  [LLVM libc](https://libc.llvm.org/math/index.html) provide useful precedents for exhaustive single-precision
  testing and hard-to-round double-precision inputs.

A useful next experiment is a batch of independent calls with identical
arithmetic in every lane. Compare scalar and vector throughput on the same
machine, including mixed magnitudes, and retain the scalar path for short
batches. A vendor library that changes rounding would need a separate,
explicitly selected numerical mode.
