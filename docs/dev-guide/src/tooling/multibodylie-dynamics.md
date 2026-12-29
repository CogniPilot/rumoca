# MultiBodyLie dynamics review

The [MultiBodyLie package documentation](https://github.com/CogniPilot/rumoca/blob/main/modelica/Rumoca/MultiBodyLie/package.mo)
describes the modeling and numerical benefits in the library browser. This
page records the measurements and the implementation details behind them.

## How Lie groups help

Ask a floating robot to turn one degree around its own up axis. That turn
is relative to where the robot is pointing now. The rotation update
composes the turn with its current orientation, which keeps the result a
valid rotation.

This also changes how we compute a gradient. A quaternion stores four
numbers, while a small physical turn has three directions. With three
more directions for translation, we can ask how the next pose changes
when we nudge the body in any of six physical directions. The reverse
calculation traces a gradient back through that same step. The CUDA
benchmark measures the time saved by working directly in these six
coordinates.

For integration, picture a body spinning in space with no external
torque. Its body axes move, so the components of angular momentum in
those axes change. An observer using fixed world axes should measure
constant angular momentum. The variational step uses the same rotation
to advance the body and express momentum in its new axes. Those two
changes cancel when momentum is read in world axes.

## Measured results

| Workload | MultiBodyLie | Reference |
| --- | --- | --- |
| MicroDuck free flight, 4,096 binary32 worlds on an RTX 3090 | 0.751 ms per step | 2.263 ms with MuJoCo Warp and reference sensors disabled |
| MicroDuck free flight, binary64 FMI 3 C | 10.2 µs per step | 22.0 µs for Rumoca's portable Warp-style equations using the same interface |
| Floating position adjoint, 16,384 binary64 worlds on an RTX 3090 | 53.5–53.9 µs per batch | 71.8–75.6 µs for the ambient quaternion adjoint of the same update |
| Torque-free rotation, 15 seconds with a 25 ms step | Maximum relative energy drift `4.7e-15` and momentum drift `6.2e-15` | Euler velocity update drifted 4.92% in energy and 2.63% in world angular momentum |

The free-flight runs prescribe efforts and disable constraints. The
adjoint benchmark measures the floating position update, including
derivative preparation. That adjoint helps methods that differentiate
through the simulation. The MicroDuck PPO benchmark differentiates its
policy and value networks and uses the simulator to collect experience.
Collision throughput, end-to-end training time, and cold export latency
require their own measurements.
[Adjoint benchmark](https://github.com/CogniPilot/rumoca/tree/main/examples/benchmarks/floating_geometry)
and [rotation tests](https://github.com/CogniPilot/rumoca/blob/main/modelica/Rumoca/Tests/FloatingGeometryTests.mo).

## MicroDuck contact and training profiles

In the paired RTX 3090 replay with 1,024 worlds, the generated CUDA step
was 16.8 times slower than MuJoCo Warp in free flight and 22.9 times slower
with contact. Both traces passed the replay tolerances. In a separate
Nsight Compute capture of the generated contact step, the kernel used
255 registers per thread, with about 2% achieved occupancy and 8.4 million
local-memory load and store sectors combined.

Nsight Systems showed Warp spreading contact-step time across smaller
kernels. Its kinematics and tiled Cholesky kernels accounted for about
9% each of the captured kernel time. In the tiled Cholesky PTX, shared
memory and warp shuffles carry the intermediate values between lanes.
The profiled factor launch issued about 2.20 million warp instructions,
reached 24.3% occupancy and recorded zero local-memory load or store
sectors.
The clocked Rumoca rollout uses one lane per world and calls its typed
physics functions from the clock kernel.

On the separate clocked walking probe, Binary32 typed calls reduced
local-memory sectors from 474 million to 254 million in a sampled
control tick. The instruction count fell from about 311 million to
201 million warp instructions. Both kernels used 255 registers per
thread and achieved 2.08% occupancy. The clock entry still contains
Binary64 operations around the typed calls.

The native CPU PPO probe collected 576 transitions. Memory moves accounted
for about 24% of CPU samples after the simulation started, including the
native code compilation in that interval. Per-world rollout buffers,
contact effort computed from narrower blocks, and hoisted servo targets
preserved the training outputs but did not improve this probe. The reduced
native task has 54 observations and a small shared actor and critic. Its
throughput is a separate measurement from the Pollen training benchmark.
[MicroDuck benchmark](https://github.com/CogniPilot/rumoca/tree/main/examples/benchmarks/microduck_training)

## Free trees and repeated solves

Use the articulated-body algorithm for a single unconstrained forward solve.
The passes in `ArticulatedBody.mo` do work linear in the number of bodies for
a tree with bounded joint dimension. The same recursion supports a spatial
wrench on each body. A revolute or prismatic joint eliminates a scalar pivot
and the floating root solves a six-dimensional system. Joint torques can
come from coupled electrical equations because the mechanical solve consumes
the evaluated efforts. [Featherstone, *Rigid Body Dynamics Algorithms*, chapter 7](https://doi.org/10.1007/978-1-4899-7560-7)

The reusable matrix operations live in `Rumoca.LinearAlgebra`. Use
`SymmetricMatrix.pack` and `unpack` for the upper triangle in row order.
`SymmetricMatrix.solveDenseVector` assumes a positive-definite matrix and
stores the factor columns as rows. `ColumnCholesky.solve` shares the pivot
refinement used in the tiled solve and accepts a device inverse root.
`Sparse.SymmetricProjection` reduces a system with coupled coordinates,
and `Sparse.TreeLDL` factors the packed matrix on the ancestor chains.

Keep the packed composite rigid-body path and its leaf-first factorization
for many right-hand sides at a fixed configuration. Repeated contact and
task-space queries are the important case. Branch sparsity changes the cost
of a mass-matrix factorization from cubic in the joint count to
`O(n d²)`, with `d` the tree depth. MuJoCo also uses a sparse mass factor.
Our portable Warp-style benchmark uses a dense factor and measures that
formulation separately. [Featherstone, 2005](https://royfeatherstone.org/papers/sparse.pdf), [MuJoCo computation](https://mujoco.readthedocs.io/en/latest/computation/)

## Numerical checks

The library CI runs `Rumoca.Tests.MultiBodyLieTests.NumericalSuite` for
mass properties, scaled inertia, multi-axis joints and constraint response.

`CenterOfMassFrame` subtracts the root origin before adding local centre of
mass offsets. It computes the common centre by a narrow reduction across
bodies. This also removes the parent-dependent sweep previously used only
to obtain the common centre. `groundWrench` subtracts the ground height
before adding the local contact offset. In the focused regression, a
common translation by `1e16` metres left the link separation representable
but previously changed the computed mass, bias, and ground load. The
revised equations produced identical values for the translated and
untranslated inputs. Going earlier than the world-space pose database is
necessary when absolute positions have already lost the link separation.
The old contact calculation differed by 93.1 N in this case.
[MuJoCo computation, spatial frames](https://mujoco.readthedocs.io/en/latest/computation/)

Physical inertia must be checked on the model data. A positive mass and a
positive-definite rotational inertia are insufficient to establish a
realizable spatial inertia. `Math.principalSpatialInertia` checks
nonnegative mass and moments, the principal moment triangle inequalities,
and zero moments for a zero-mass body. Build the inertia when preparing
the model. `PhysicalInertia` checks these conditions and the kinetic-energy
quadratic in a rotated principal frame. [Wensing, Kim, and Slotine, 2017](https://arxiv.org/abs/1701.04395)

Long chains and mixed translational and angular coordinates can be ill
conditioned even with valid inertias. Measure scaled residuals and compare
Float32 with Float64 before choosing precision. `Rumoca.LinearAlgebra.Sparse.TreeLDL.factorScaled`
equilibrates the diagonal and rejects pivots at or below the coordinate
count times the caller's machine epsilon. Supply `2^(-23.0)` for binary32
or `2^(-52.0)` for binary64. Reuse the accepted
factor and reciprocal scales through `solveScaled` until the inertia
changes. MicroDuck uses this for its reference contact weights.
`ScaledTreeInertia` checks two right-hand sides on a branching mixed-scale
matrix and exercises a pivot accepted at the binary64 threshold and
rejected at the binary32 threshold. Avoid diagonal jitter unless it represents
declared physical compliance or an explicitly selected numerical
regularization. [Featherstone, 2004](https://royfeatherstone.org/abstracts.html)

A generated `cuda-ode` binary32 probe on an RTX 3090 exercised an inertia
diagonal of `1e-40`. It returned `1.60000336` for a contraction with
binary64 reference `1.6`. The same probe required rejection of a
near-dependent inertia at the binary32 threshold.

A per-pivot assertion in the connected-body dense solve increased projection
calls in the MicroDuck standing test from 100,958 to 147,071 without
improving the invalid-input diagnostic. The trial was reverted. Qualify
the inertia and solver status at their boundaries before adding assertions
to the equations processed by the DAE structural pass.

## Packed symmetric equations

Use the checked packed library directly, or import the operator record for
matrix-vector products. Both forms call `SymmetricMatrix.mulVec`.

```modelica
import Packed = Rumoca.LinearAlgebra.SymmetricMatrix.Packed;
parameter Packed inertia(n=2, entries={4,1,3});
Real velocity[2];
Real momentum[2] = inertia*velocity;
```

The dimension and storage are set together. `entries` contains the upper
triangle in row order. A product between two symmetric matrices generally
has dense output, so it should use an operation that declares that result.

## Constraints and integration

The free-tree recursion covers open trees. Closed mechanisms, redundant
constraints and hard contacts need a constrained solve in addition to the
tree solve. `ArticulatedBody.blockAcceleration` accepts a body-frame motion
subspace and its joint bias for each joint. It eliminates each joint with
one small SPD factorization and reuses its solutions in the outward pass.
The spherical-joint test checks dense force balance and the mixed-joint
test checks the moving-frame terms against the scalar recursion.

`TreeConstraints.response` uses one accepted inertia factor to build the
response and symmetric Delassus matrix for several rows. Use
`projectBilateral` on independent rows and check its acceptance status
before applying the correction. `frictionalImpact` minimizes kinetic
energy over an elliptic impulse cone. With sliding this associated cone
model can produce a separating normal velocity. MicroDuck's existing
regularized pyramidal contact solve models a different contact law.
`TreeConstraintResponse` exercises near-toggle closure, rank rejection,
and sticking and sliding impact.

Sparse KKT factorization is a strong reference for bilateral
constraints. For many constraint rows on a tree, compare reuse of the
packed mass factor with a direct Delassus construction such as PV-OSIMr,
which reports `O(n + m²)` for `m` constraints. Benchmark by topology,
contact count and residual to a common tolerance. [Carpentier, Budhiraja, and Mansard, 2021](https://roboticsproceedings.org/rss17/p017.html), [Sathya, Decre, and Swevers, 2024](https://arxiv.org/abs/2310.03676)

The compliant sphere force law is useful when its contact and damping
parameters describe the intended model. Sampling corners preserves a box's
minimum plane gap but does not reproduce a distributed pressure field. For
hard contact, compare against a solver of the intended frictional
complementarity problem and test unilateral gap, friction-cone violation,
and energy behavior. Kamino is a recent GPU reference for contact with
kinematic loops and heterogeneous batches. Its maximal-coordinate solver
addresses a different workload from the unconstrained tree benchmark.
[Le Lidec et al., 2024](https://arxiv.org/abs/2304.06372), [Carpentier, Montaut, and Le Lidec, 2024](https://arxiv.org/abs/2405.17020), [Tsounis et al., 2026](https://arxiv.org/html/2603.16536v1)

The quaternion exponential preserves the representation of rotation. The
full semi-implicit step remains first order and its accuracy and stability
also depend on force stiffness, time step, and event handling. Use a step-size
sweep and measure energy and angular momentum in unforced tests, energy
decay with damping, and constraint drift for closed loops.
[Holzinger, Arnold, and Gerstmayr, 2024](https://link.springer.com/article/10.1007/s11044-024-09970-8)

`FreeRigidBody.variationalStep` solves the discrete Legendre equation for
torque-free rotation in principal axes. It uses the accepted rotation to
transport body angular momentum, preserving world angular momentum in
exact arithmetic. A step outside the solver's local branch is rejected.
[Lee, Leok, and McClamroch, 2005](https://mathweb.ucsd.edu/~mleok/pdf/LeLeMc2005_lgvi.pdf)

Use the existing [MultiBody coverage ledger](multibody-coverage.md)
for standard-library comparison cases. The numerical qualification matrix
should include an unloaded long chain, a branched tree with unequal armature,
a mixed revolute/prismatic tree with body forces, a closed four-bar near a
singular configuration, and frictional touchdown. For each, record the
accepted model domain, the normalized dynamics and constraint residuals,
and the cost per accepted step. Repeat the large-coordinate and high
mass-ratio cases on Float32 targets with Float64 references.

## Deployment and differentiation

The measured generated tree kernel still has around 3.3% achieved GPU
occupancy. Use checked Solve dependence information to try bounded
subtree stages and shorter live ranges, while batching independent worlds
and leaving model state resident on the device. Compare launch overhead,
local-memory traffic and full-step throughput. GRiD demonstrates the value
of combining parallelism within a tree with parallelism across examples.
Divide-and-conquer is an alternative for deeper trees when that additional
parallelism pays for its intermediate work.
[Plancher et al., 2022](https://arxiv.org/abs/2109.06976), [Featherstone, 1999](https://doi.org/10.1177/02783649922066628)

`FloatingStepSensitivity` computes Jacobian-vector and adjoint products
for the floating position update in six local SE(3) perturbation
coordinates. The configuration is still stored as a translation and a
quaternion. The derivative transports both root pose perturbations with
the same body-frame rotation and uses the SO(3) right Jacobian for the
angular velocity perturbation. The unit test compares both products
against the central group difference and checks that the quaternion sign
has no effect. The [CUDA benchmark](https://github.com/CogniPilot/rumoca/tree/main/examples/benchmarks/floating_geometry)
compares the generated tangent pullback with an ambient quaternion
pullback of the same update.
[Solà, Deray, and Atchuthan, 2018](https://arxiv.org/abs/1812.01537)

Over two runs the maximum component difference between the two pullbacks
was `4.5e-16`. Nsight Compute counted 438,784 executed warp instructions
for the tangent kernel and 546,304 for the ambient kernel. The tangent
kernel used 108 registers per thread and the ambient kernel used 80.

For repeated derivatives of the dynamics, use analytic RNEA and ABA
derivatives as independent references for the generated JVP and VJP. The
factor and the tree traversal can be shared with the forward calculation.
At active-set changes and impacts, specify which discrete map is being
differentiated. A gradient of a smoothed force law answers a different
question from a derivative of a hard impact map.
[Carpentier and Mansard, 2018](https://www.roboticsproceedings.org/rss14/p38.html), [Geilinger et al., 2020](https://arxiv.org/abs/2007.00987)
