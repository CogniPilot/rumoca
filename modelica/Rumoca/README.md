# Rumoca Library

This package contains reusable Modelica components and numerical functions.
Check which language features and external libraries your tool supports before
running a particular model.

Read class documentation and browse the packages by Git revision in the [Modelica reference](https://cognipilot.github.io/rumoca/library/reference.html).

The [benchmark guide](https://github.com/CogniPilot/rumoca/tree/main/examples/benchmarks) lists the cross-language comparisons and how to reproduce them.

## Use it

Solve a two-equation linear system using the numerical functions embedded
in the Rumoca CLI. Save this as `Example.mo` in a new directory.

```modelica
model Example
  import Rumoca.LinearAlgebra.solve;
  Real x[2, 1] = solve([2, 0; 0, 4], [1 + time; 1]);
end Example;
```

```sh
rumoca sim Example.mo --numerics --t-end 1 --dt 0.5 -o example.csv
```

Here `solve(A, b)` finds a column `x` satisfying `A*x = b`. The first equation
is `2*x[1,1] = 1 + time` and the second is `4*x[2,1] = 1`. At 0, 0.5 and 1 s,
look for 0.5, 0.75 and 1 in `x[1,1]` and a constant 0.25 in `x[2,1]`.
The example uses the numerical value of time in seconds.

To use the library source from a checkout, replace `--numerics` with
`--source-root /path/to/rumoca/modelica`. The root is the **parent**
of the `Rumoca` directory. Some packages also need the Modelica Standard
Library. See [library lookup](../../docs/user-guide/src/language/libraries.md).

In OpenModelica, load the package from a scripting session with
`loadFile("/path/to/rumoca/modelica/Rumoca/package.mo");` before loading
your model.

## Packages

| Package | Purpose |
|---|---|
| `Actuators` | Motor, drive, and transmission models |
| `Astronomy` | Ephemerides, celestial reference frames and observer coordinates |
| `Atmosphere` | Atmospheric composition and optical transport |
| `Audio` | Sound driven by committed simulation observations |
| `Avionics` | Pure-Modelica sensor and navigation contracts |
| `Benchmarks` | Reference implementations for performance benchmarks |
| `CFD` | Computational fluid dynamics for volume meshes and lifting surfaces |
| `Collision` | Rigid-shape queries and balanced contact wrenches |
| `Communications` | Complex-baseband channel models and signal processing |
| `Compute` | Device specifications and execution time models |
| `Control` | Reusable control algorithms |
| `DifferentialEquations` | Numerical integration of ordinary differential equations |
| `Estimation` | Aided inertial filters and delayed fusion |
| `GeneralRelativity` | Metric curvature, stress-energy, weak-field perturbation theory, geodesics and field solvers in the (-+++) convention |
| `Geodesy` | Local-frame and geodetic conversion helpers |
| `GNSS` | Satellite geometry and receiver observations for a local world |
| `GUI` | Shared host actions for simulation viewers |
| `Hardware` | Execution time estimates for prepared work groups |
| `IO` | Read-only file access, text and structured data readers, and in-memory MAT v4, v6 and v7 encoding |
| `LieGroups` | Lie group library for rigid body mechanics |
| `FEA` | Structural finite elements |
| `FFT` | Fast Fourier transforms of any length in Modelica |
| `LinearAlgebra` | Dense, banded and sparse matrix operations and factorizations |
| `Marine` | Surface and submerged marine vehicle simulation |
| `MathUtilities` | General scalar and array math utilities |
| `Meshing` | Three-dimensional finite-volume meshes for closed triangulated solids |
| `MultiBodyLie` | MSL MultiBody rewritten on articulated-body connectors (layout and names follow Modelica.Mechanics.MultiBody) |
| `NeuralNetworks` | Shape-static neural-network inference primitives |
| `Optimization` | Constrained quadratic programs and gradient-based design search |
| `Planning` | Path and trajectory planning algorithms |
| `Polynomials` | Dimension-generic polynomial construction, analysis and cubic spline interpolation |
| `ReinforcementLearning` | Environment interfaces and policy training methods |
| `Rendering` | Rendering and differentiable computer vision |
| `RigidBody` | Reusable rigid-body dynamics |
| `SLAM` | Visual inertial localization, mapping and loop closure |
| `Simulation` | Entities, Components, Systems and Resources: a domain-neutral core and a robotics layer |
| `Tests` | Assertion-based tests for the reusable Modelica libraries |
| `Vision` | Calibrated visual acquisition, matching and registration |
| `Weather` | Evaluate decoded weather snapshots using the simulation clock |

The source tree includes `Tests`. The [core-only assembly](../packs/RumPakStd/README.md#build-from-the-checkout) omits that package.

## License

Apache-2.0; see [LICENSE](../../LICENSE) and [NOTICE](../../NOTICE) at the repository root. The release zip carries both at its root.

See the [Modelica library conventions](../../docs/dev-guide/src/contributing/modelica-library.md) for contributing.

The Modelica tools' documentation browsers display the package and class
reference from `Documentation(info=...)`. The
[MultiBodyLie benchmarks](../../docs/dev-guide/src/tooling/multibodylie-dynamics.md)
are in the Developer Guide.
Originally developed as CogniPilot/modelica_models.

## Composing entities and worlds

Authored worlds and entities live in the independent [Standard Pack](../packs/RumPakStd/README.md). The core release contains `Rumoca` for users of reusable packages such as `Rumoca.FFT`. The Standard Pack release includes both Modelica packages at matching versions.

Select the world and entity independently in a Modelica scenario. Each platform's `System.mo` adapts its native plant to the common world interface. Controllers and physical parameters can be modified on the plant. Reusable ECS systems are in `Rumoca.Simulation.Systems`.

For a working example, fly the RDD2 over the Ocean world. The world instantiates `RumPakStd.Entities.Rdd2.Rdd2Survey`, supplies the wind at the drone and the pose and velocity of the landing deck, and returns the drone’s contact forces and moments to the boat. You can follow both directions of the coupling in the world model. [Ocean world source](../../modelica/packs/RumPakStd/Worlds/Ocean/World.mo) · [Interactive examples](../../README.md#learning-across-domains)

The system supplies ENU station positions. The world returns wind, water velocity, free-surface height and terrain height at each station. The Ocean world exposes a per-station fitted-flow correction. The basin currently provides mean current and wave elevation, and the tunnel provides the commanded open jet. These fields have different fidelity. A platform package can also supply alternative dynamics, such as `Cubs2.Kinematic` for prescribed-airspeed route studies.

## Licenses and attribution

McAllister Park and Farm share the Lafayette terrain survey. McAllister Park adds the Wabash River with a prescribed current and an estimated submerged bed. Farm uses the dry terrain and an authored agricultural layout. Both packages include a downloadable 3D scene and preview. [McAllister Park sources](../../modelica/packs/RumPakStd/Worlds/McAllisterPark/Resources/README.md) · [Farm sources](../../modelica/packs/RumPakStd/Worlds/Farm/Resources/README.md).

The Modelica sources, package metadata, original browser code and documentation are distributed under the [Apache License 2.0](../../LICENSE). See [NOTICE](../../NOTICE) for authors, source projects and model-specific credits. The Ocean harbor terrain, fish models, crane, hull-flow cases and caustic tile were adapted from [CogniPilot Ocean Web](https://github.com/CogniPilot/ocean_web). The Auckland rig uses published AC33 sail geometry and tap positions.

Every shared music and sound file has its own row with creator, source, license and edits in the [audio README](../../modelica/packs/RumPakStd/Resources/Audio/README.md). The preview images, GLBs and visualization modules under the individual system and world packages are credited in [NOTICE](../../NOTICE), including the RDD2 mesh and preview by CogniPilot Foundation (Apache-2.0), the MicroDuck rig by Pollen Robotics (CC BY-NC-SA 4.0), the G1 preview based on Unitree Robotics meshes (BSD-3-Clause) and the marine-animal and diver artwork based on Quaternius assets (CC0).

The Hobie race predictor and planner are adapted from the Apache-2.0 Ocean Web NPC controller. Sailing tactics own the VMG course selection. The three-knot Hobie predictor owns the sail polar, wind scenarios, heading limits and mark-approach cost. The reusable sampling update and coordinate-search step are in [Control.Mpc](Control/Mpc).

The hull-station drag correction, duct damping, seawater properties, surface wake, actuator-lag controller, Piccard power and dry inertia, RDD2 telemetry, Hobie telltales, diver swim policy, and AC33 pressure-rig flow samplers originated in CogniPilot Ocean Web under Apache-2.0. The pressure rig's streamline and vorticity samplers evaluate the regularized steady vortex-lattice field. Its unsteady ring-lattice wake is a separate calculation. The Piccard pack and mass distribution are estimates. [Original Modelica sources](https://github.com/CogniPilot/ocean_web/tree/59b7035) · [Vehicle calibration and references](https://github.com/CogniPilot/ocean_web/blob/59b7035/MODEL-SOURCES.md)
