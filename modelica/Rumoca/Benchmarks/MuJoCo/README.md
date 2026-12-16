# MuJoCo solver comparisons

`Native` contains the Float64 CPU reference arithmetic. `Warp` contains the
Float32 CUDA reference arithmetic. Select `Warp.Cuda.solve` for the NVIDIA
benchmark. The solver itself uses the same Modelica implementation across
devices, with explicit bindings for the four Warp arithmetic operations that
require NVIDIA instructions.

## MicroDuck CUDA replay

[`WarpDenseCuda`](Examples/WarpDenseCuda.mo) takes the prepared mass matrix,
Jacobian, smooth dynamics, warm start, and scalar contact rows for one
MicroDuck solve. It invokes the selected solver on the replay clock and
publishes acceleration, constraint forces, generalized force, and the
Integer iteration count. The mass-matrix indexing in this fixture describes
MicroDuck. The reusable solver accepts that indexing as input.

Copy the repository's [FMI 3 target directory](../../../../crates/rumoca-phase-codegen/src/templates/fmi3)
and set these entries in its `target.toml`.

| Section | Entry |
| --- | --- |
| Top level | `fmi_call_precision = "f32"` |
| `[specialization]` | `device_arithmetic = "nvptx-f32"` |
| `[capabilities.tensor]` | `dtypes = ["f64", "f32"]` |

From the repository root, export the fixture and build the CUDA lane with the
toolchain described in the [FMI 3 CUDA example](../../../../examples/codegen/cuda-fmi3).
Set `target` to the copied target directory, `out` to the output directory, and
`MSL_ROOT` to the Modelica Standard Library's `Modelica` directory.

```sh
benchmark=modelica/Rumoca/Benchmarks/MuJoCo
model=Rumoca.Benchmarks.MuJoCo.Examples.WarpDenseCuda
rumoca compile "$benchmark/Examples/WarpDenseCuda.mo" -m "$model" \
  --source-root modelica/Rumoca --source-root "$MSL_ROOT" --target "$target" -o "$out"
export FMI_INCLUDE="$PWD/crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers"
node examples/codegen/cuda-fmi3/build.mjs "$out/${model//./_}" "$out/cuda"
```

For solver-only comparisons, supply identical prepared inputs to the
generated typed call and MuJoCo Warp 4.1.0. Compare Float32 outputs as bit
patterns and the iteration count as an integer. To check an intermediate
Newton iteration, cap the Modelica call at that iteration and compare with
the corresponding Warp capture. Report the CUDA architecture and toolchain
with the result, since the approximation instructions are device-dependent.
This fixture measures the solve after dynamics and collision preparation.
