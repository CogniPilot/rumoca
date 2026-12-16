# MuJoCo solver comparisons

This package contains the MuJoCo reference ports and their benchmark fixtures.
Select them explicitly when comparing against MuJoCo.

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
Integer iteration count. [`WarpDenseEulerCuda`](Examples/WarpDenseEulerCuda.mo)
also advances position and velocity. It passes the inertia product carried
through Newton into the damped Euler solve. Both fixtures use the same
MicroDuck indexing, which the reusable solver accepts as input.

[`WarpSpatialEulerCuda`](Examples/WarpSpatialEulerCuda.mo) starts from
prepared motion axes and spatial inertias. It computes the packed mass
matrix, bias and damping forces, and smooth acceleration before invoking
Newton and Euler. This replay takes applied joint forces and prepared
constraint rows as inputs.

[`WarpFrameEulerCuda`](Examples/WarpFrameEulerCuda.mo) starts from world
body and joint frames. It computes subtree centers, shifted spatial
inertias, and motion axes before the smooth dynamics. It publishes these
intermediate results for bit-pattern comparisons.

[`WarpPositionEulerCuda`](Examples/WarpPositionEulerCuda.mo) computes those
world frames from the joint positions and fixed body and joint data. It
also publishes the body, inertial, and joint frames. The applied joint
forces and constraint rows are inputs to this replay.

[`WarpContactEulerCuda`](Examples/WarpContactEulerCuda.mo) assembles the
rigid pyramidal constraint rows from a geometric contact. Its outputs
include the Jacobian, row velocities, reference accelerations, and
inverse regularization. The replay takes the contact geometry and
applied joint forces as inputs.

[`WarpPlaneSphereEulerCuda`](Examples/WarpPlaneSphereEulerCuda.mo) runs the
MicroDuck benchmark from joint state, a servo action, and the fixed model
and resolved contact-pair parameters. It computes the applied forces,
detects contact between a fixed plane and the attached sphere, and
advances the state and simulation time. Use nominal damping 0.053 and
stop damping 0.9 for the reference servo.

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
fixture=WarpDenseCuda
model="Rumoca.Benchmarks.MuJoCo.Examples.$fixture"
rumoca compile "$benchmark/Examples/$fixture.mo" -m "$model" \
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
For the Euler replays, set `fixture` to `WarpDenseEulerCuda`,
`WarpSpatialEulerCuda`, `WarpFrameEulerCuda`, `WarpPositionEulerCuda`,
`WarpContactEulerCuda`, or `WarpPlaneSphereEulerCuda`.
In a chained check, feed the preceding generated position, velocity, and
acceleration back as the next state and warm start. Supply the freshly
prepared inputs for the selected replay at each step. For the plane and
sphere fixture, also feed back the simulation time and supply the next
recorded action.
