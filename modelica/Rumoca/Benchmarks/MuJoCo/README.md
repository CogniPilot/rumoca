# MuJoCo solver comparisons

`Rumoca.Benchmarks.MuJoCo` is the entry point for the MuJoCo 4.1.0 and
MuJoCo Warp 4.1.0 comparisons. The Modelica reference solvers, replay
models, and MicroDuck fixture data live here. The replay models select their
solver explicitly.

Use this package for reference comparisons and regression replays. Keep
new reference methods and their fixture data alongside the existing
benchmarks here.

`Native` contains the Float64 CPU reference arithmetic. `Warp` contains the
Float32 CUDA reference arithmetic. Both use [`ConstraintState`](ConstraintState.mo)
for the integer row states published in reference traces.
Select `Warp.Cuda.solve` for the NVIDIA
benchmark. The solver itself uses the same Modelica implementation across
devices, with explicit bindings for the four Warp arithmetic operations that
require NVIDIA instructions.

`Examples` contains the MicroDuck replay models, their layout and servo
inputs, and standalone arithmetic checks. `MuJoCoMicroDuckFree` and
`MuJoCoMicroDuckCollision` are the closed-loop Modelica references for the
pinned GPU comparison. Run the checks from the repository
root with `MSL_ROOT` set to the Modelica Standard Library's `Modelica`
directory.

```sh
benchmark=modelica/Rumoca/Benchmarks/MuJoCo
rumoca sim "$benchmark/Examples/ArithmeticChecks.mo" \
  --model Rumoca.Benchmarks.MuJoCo.Examples.ArithmeticChecks \
  --source-root modelica/Rumoca --source-root "$MSL_ROOT" --t-end 0.001
```

## MicroDuck native CPU replay

[`NativeSmoothDynamics`](Examples/NativeSmoothDynamics.mo) computes
kinematics, subtree centers, motion axes, composite inertia, and
Newton–Euler bias from the joint state and fixed model data. It
publishes the native packed mass matrix, its factor, and the smooth
acceleration. The fixture supplies linear damping and external
generalized forces as inputs.

[`NativeEulerReplay`](Examples/NativeEulerReplay.mo) feeds those dynamics
into the native primal solver and Euler ports. The replay accepts either no
constraints or the four prepared rows of the MicroDuck pyramidal contact.
It computes the smooth constraint residual, solves for acceleration and
constraint forces, and advances the joint state and simulation time.

[`NativePlaneSphereEuler`](Examples/NativePlaneSphereEuler.mo) takes the fixed plane, attached sphere, and
resolved contact material as inputs. It detects the contact and assembles
its dense contact rows before the primal solve and Euler update. Set the structural
parameter `contactDimension` to MuJoCo's `condim` of 1, 3, 4, or 6.
An active contact produces one normal row or four, six, or ten pyramidal
rows. Set `elliptic = true` to use the native elliptic cone, with
one row per contact dimension and an optional `solrefFriction` input.
The fixture publishes
the contact frame and point, row count, Jacobian, row velocities,
reference accelerations, and regularization. Contacts inside the gap
appear in the contact count and contribute zero rows.

[`NativePyramidalContactsEuler`](Examples/NativePyramidalContactsEuler.mo)
replays an ordered list of plane–sphere pairs with a common `contactDimension`.
Set `sphereBody` in native pair order, and supply the geometry and material
arrays in that same order. `contactCount` gives the populated prefix of the
contact geometry outputs, and `activeRows` gives the populated prefix of the
constraint arrays. A detected contact inside the gap contributes only to
`contactCount`. The solver uses `activeRows` to reproduce MuJoCo's reduction
order as the number of active contacts changes.

The native Euler fixtures default to `Primal.Method.Newton`. Set `solver` to
`Rumoca.Benchmarks.MuJoCo.Native.Primal.Method.ConjugateGradient` to
compare the native preconditioned Hager–Zhang CG method. The methods
share the same constraint, warm-start, and line-search arithmetic.
Set `solver` to
`Rumoca.Benchmarks.MuJoCo.Native.Primal.Method.ProjectedGaussSeidel`
to select the native dual projected Gauss–Seidel solver. The
`NativePlaneSphereEuler` fixture accepts this solver with both cone
options. The Euler fixtures form the dense projected metric from the
packed inertia factor used by smooth dynamics.

[`NativeDensePrimal`](Examples/NativeDensePrimal.mo) replays Newton or CG
from a prepared state with equality, dry-friction, and unilateral rows.
Supply the active prefix in that order, along with the Jacobian, row data,
packed inertia, and its factor. With `elliptic = true`, the contact rows
can also include elliptic blocks of width 3, 4, or 6. Give the width,
tangent coefficients, and effective slope in `coneWidth`, `coneFriction`,
and `coneMu` at each cone's first row. Keep the reference row order,
including any intervening unilateral rows. The fixture follows the native
four-contact batching when consecutive cones have the same width. Use
`iterationLimit` to compare an accepted iterate and read the resulting
acceleration, forces, and row states.

[`NativeDensePGS`](Examples/NativeDensePGS.mo) exposes the dense
projected metric, initial force, final dual state, and scaled improvement.
Supply the Jacobian, prepared row data, and inertia factor. Set
`usePreparedMetric = true` to supply a captured `efc_AR` directly.
The active row prefix supports equalities, dry friction, and scalar
unilateral rows. Set `elliptic = true` to include elliptic contact blocks of
3, 4, or 6 consecutive rows. At the first row of each block, supply its
width in `coneDimensions`, its tangent coefficients in `coneFriction`,
and its resolved cone slope in `coneMu`. Set `coneDimensions` to zero at
scalar rows and at the remaining rows of each block. Change the run-time
`iterationLimit` to compare individual sweeps up to the structural
`sweepCapacity`.

[`NativeEllipticContact`](Examples/NativeEllipticContact.mo) replays an
active elliptic contact of dimension 3, 4, or 6 from its geometric contact
and the current motion axes. It publishes the assembled rows, force, cost,
cone region, and low-rank Hessian contribution. Given a residual, search
direction, and trial step, it also evaluates the shifted line objective
and its first two derivatives. Use this fixture to inspect a trial point
and `NativePlaneSphereEuler` to compare the solved steps.

Export a native replay with the default `fmi3` target.

```sh
benchmark=modelica/Rumoca/Benchmarks/MuJoCo
fixture=NativePyramidalContactsEuler
rumoca compile "$benchmark/Examples/$fixture.mo" \
  --model "Rumoca.Benchmarks.MuJoCo.Examples.$fixture" \
  --source-root modelica/Rumoca --source-root "$MSL_ROOT" \
  --target fmi3 -o build/mujoco-native
```

For bit-pattern comparison with native MuJoCo 4.1.0, compile the exported
sources with Float64 arithmetic and floating-point contraction disabled.
In a chained replay, feed the previous generated position, velocity,
acceleration, and time back as the next step's inputs.

## MicroDuck CUDA replay

[`WarpEllipticContactCuda`](Examples/WarpEllipticContactCuda.mo) replays
the force, region, and dense Newton Hessian for one prepared Warp
elliptic contact of dimension 3, 4, or 6. Supply the cone residual,
friction data, Jacobian, and packed inertia. The fixture publishes
the virtual row coefficients and weights used to contract the cone
curvature into the Hessian. These outputs can be compared with
`efc.force`, `efc.state`, `cone_coef`, `cone_weight`, and `h`
from the Warp 4.1.0 solver context.

[`WarpEllipticLineCuda`](Examples/WarpEllipticLineCuda.mo) exposes the
packed cone quadratics, origin derivatives, and independent trial
evaluations for a prepared contact. [`WarpEllipticSearchCuda`](Examples/WarpEllipticSearchCuda.mo)
replays the complete bracket search from a prepared Newton or CG ray.
Compare its accepted step, improvement, and exhaustion flag with
`alpha`, `improvement`, and `ls_exhausted` in the Warp solver context.

[`WarpDenseLineSearchCuda`](Examples/WarpDenseLineSearchCuda.mo) replays
that search over a prepared constraint system. Give the counts of the
leading equality and dry-friction rows in `equalities` and `frictionRows`,
and supply the friction-loss limits in row order. Set `elliptic = false`
for pyramidal contacts. Both cone modes use the same Warp row arithmetic.

[`WarpSparseNewtonHessianCuda`](Examples/WarpSparseNewtonHessianCuda.mo)
replays the deterministic sparse Hessian with a prepared packed Jacobian,
its reference groups, and the unit DOF friction row for each axis. It uses
Warp's three exponent bins to reduce contributions to each upper entry.
Set `factor = true` and supply the gradient to compare the first Newton
direction and its reductions. This fixture covers the assembled matrix and
factorization at a prepared iterate.

[`WarpDenseEllipticConjugateGradientCuda`](Examples/WarpDenseEllipticConjugateGradientCuda.mo)
and [`WarpDenseEllipticNewtonCuda`](Examples/WarpDenseEllipticNewtonCuda.mo)
replay the prepared dense MicroDuck constraint solves. Enter each
elliptic block's width and friction coefficients at its normal row.
Use zero widths at scalar and tangent rows. The Newton fixture rebuilds
the Hessian at each iterate and takes its reference tile width as a
structural parameter. The CG fixture takes the reference upper inertia
factor. Set `rowTileWidth` on the Newton fixture to the width of the
reference constraint contraction tile, including its padding. Set
`iterationLimit` to compare an individual iterate up to the structural
`sweepCapacity`.

[`WarpDenseCuda`](Examples/WarpDenseCuda.mo) takes the prepared mass matrix,
Jacobian, smooth dynamics, warm start, and scalar contact rows for one
MicroDuck solve. It invokes the selected solver on the replay clock and
publishes acceleration, constraint forces, generalized force, and the
Integer iteration count. [`WarpDenseEulerCuda`](Examples/WarpDenseEulerCuda.mo)
also advances position and velocity. It passes the inertia product carried
through Newton into the damped Euler solve. Both fixtures use the same
MicroDuck indexing, which the reusable solver accepts as input.

[`WarpDenseConjugateGradientCuda`](Examples/WarpDenseConjugateGradientCuda.mo)
replays the dense, awake Euler constraint solve with the Warp
Hager–Zhang conjugate-gradient method. It takes the prepared upper
Cholesky factor of the inertia and the active coordinates of the
Jacobian. Use `iterationLimit` to compare a particular iteration with a
Warp capture. The outputs include the carried inertia product.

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
advances the state and simulation time. Set `elliptic = true` to use raw
normal and tangent rows for contact dimensions 1, 3, 4, and 6. Supply the
pair's resolved `solrefFriction` to specify separate tangential damping.
For elliptic Newton, set `rowTileWidth` to the reference constraint tile
width. Use nominal damping 0.053 and stop damping 0.9 for the reference
servo. The default solver is
`Warp.Cuda.Method.Newton`. For CG, extend the fixture with
`solver = Rumoca.Benchmarks.MuJoCo.Warp.Cuda.Method.ConjugateGradient`.
The smooth solve and conjugate-gradient preconditioner share the same
inertia factor.

Copy the repository's [cuda-ode target directory](../../../../crates/rumoca-phase-codegen/src/templates/cuda-ode)
and set these entries in its `target.toml`. The `[specialization]` table
also needs the remaining fields of the schema in
[SPEC_0057](../../../../spec/SPEC_0057_TARGET_BOUND_ARITHMETIC.md).

| Section | Entry |
| --- | --- |
| Top level | `call_precision = "f32"` |
| `[specialization]` | `device_arithmetic = "nvptx-f32"` |
| `[capabilities.tensor]` | `dtypes = ["f64", "f32"]` |

cuda-ode runs one CUDA thread per world and advances a periodic model one
clock tick per launch. Wrap the fixture's `evaluateStep` in a model that
calls it in `when sample(period, period)`, with the state, warm start, and
simulation time held in `discrete` variables and passed back through
`pre`. Set `target` to the copied target directory, `out` to the output
directory, and `MSL_ROOT` to the Modelica Standard Library's `Modelica`
directory.

```sh
rumoca compile Wrapper.mo -m Wrapper \
  --source-root modelica/Rumoca --source-root "$MSL_ROOT" --target "$target" -o "$out"
nvcc -cubin -O3 -fmad=false -arch=sm_86 -o "$out/ode.cubin" "$out/Wrapper_ode.cu"
```

Launch `Wrapper_load_starts_batch` and `Wrapper_initialize_batch` once,
then `Wrapper_clock_tick_batch` once per step. Build with `-fmad=false`:
contraction of the surrounding arithmetic into fused multiply-adds changes
the last bits. With that flag, the plane and sphere replay matches the
MuJoCo Warp 4.1.0 capture bit for bit after 24 chained steps with
recorded actions.

For solver-only comparisons, choose the solver fixture above and supply
identical prepared inputs to the generated cuda-ode step and MuJoCo Warp
4.1.0. Compare Float32 outputs as bit patterns and the iteration count as
an integer. To check an intermediate iterate, set the runtime
`iterationLimit` on a fixture that exposes it and compare with the
corresponding Warp capture. Report the CUDA architecture and toolchain
with the result, since the approximation instructions are device-dependent.
The four dense Newton and CG fixtures accept leading equality and dry-friction
rows through `equalities`, `frictionRows`, and `frictionLoss`. Compare
`iterationLimit` prefixes to locate the first difference in a solve.
For the Euler replays, set `fixture` to `WarpDenseEulerCuda`,
`WarpSpatialEulerCuda`, `WarpFrameEulerCuda`, `WarpPositionEulerCuda`,
`WarpContactEulerCuda`, or `WarpPlaneSphereEulerCuda`.
In a chained check, feed the preceding generated position, velocity, and
acceleration back as the next state and warm start. Supply the freshly
prepared inputs for the selected replay at each step. For the plane and
sphere fixture, also feed back the simulation time and supply the next
recorded action.
