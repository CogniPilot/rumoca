# Checked DAE Report Target

Use this target to inspect the differential-algebraic equations (DAE)
before choosing a numerical solver. From the repository root, with the
repository Rust toolchain, run the command below.

```bash
cargo run -p rumoca -- \
  compile examples/models/SympyDecay.mo \
  --model SympyDecay \
  --target examples/codegen/checked_dae_report \
  --output examples/codegen/gen/sympy_decay_checked_dae_report
```

Open `examples/codegen/gen/sympy_decay_checked_dae_report/SympyDecay_checked_dae.txt`.
Expect two scalar variables, state `x` and parameter `k`.
`continuous_owners 1` represents the single rate equation `der(x) = -k*x`.
The report describes the equations. For a time trace or derivatives in
Python, use the [decay walkthrough](../README.md).
