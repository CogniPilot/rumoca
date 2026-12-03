# RML, the rumoca Modelica library

Vendor independent: plain standard Modelica, usable from any tool.

The [benchmark guide](https://github.com/CogniPilot/rumoca/tree/main/infra/benchmarks) lists the cross-language comparisons and how to reproduce them.

## Use it

With rumoca, put this directory on `MODELICAPATH`, next to the Modelica Standard
Library, which some packages use:

```sh
export MODELICAPATH=/path/to/rumoca/modelica:/path/to/ModelicaStandardLibrary
rumoca sim Example.mo --model Example --t-end 1 --output example.html
```

`LinearAlgebra`, `MathUtilities`, `Optimization` and `Polynomials` are built into
rumoca and need no path; a package of the same name on `MODELICAPATH` is used
instead. The other packages are not built in; use them from `MODELICAPATH`.

With OpenModelica, load the packages you use from a script:

```modelica
loadFile("/path/to/rumoca/modelica/LinearAlgebra/package.mo");
```

`Example.mo`:

```modelica
model Example
  import LinearAlgebra.solve;
  Real x[2, 1] = solve([2, 0; 0, 4], [1 + time; 1]);
end Example;
```

## Packages

| Package | |
|---|---|
| `Avionics` | Pure-Modelica sensor and navigation contracts |
| `Collision` | Rigid-shape queries and balanced contact wrenches |
| `Control` | Reusable control algorithms |
| `Estimation` | Aided inertial filters and delayed fusion |
| `GeneralRelativity` | Metric curvature, stress-energy, weak-field perturbation theory, geodesics and field solvers in the (-+++) convention |
| `Geodesy` | Local-frame and geodetic conversion helpers |
| `LieGroups` | Lie group library for rigid body mechanics |
| `LinearAlgebra` | Dimension-generic numerical linear algebra for estimation and control |
| `Marine` | Surface and submerged marine vehicle simulation |
| `MathUtilities` | General scalar and array math utilities |
| `Meshing` | Three-dimensional finite-volume meshes for closed triangulated solids |
| `MultiBodyLie` | MSL MultiBody rewritten on articulated-body connectors (layout and names follow Modelica.Mechanics.MultiBody) |
| `NeuralNetworks` | Shape-static neural-network inference primitives |
| `Optimization` | Convex optimization primitives for contact and control |
| `Planning` | Path and trajectory planning algorithms |
| `Polynomials` | Dimension-generic polynomial construction and analysis |
| `RigidBody` | Reusable rigid-body dynamics |
| `SLAM` | Visual inertial localization, mapping and loop closure |
| `Tests` | Assertion-based tests for the reusable Modelica libraries |
| `Vehicles` | Reusable vehicle models and named vehicle configurations |
| `Vision` | Calibrated visual acquisition, matching and registration |

Each package documents its own classes.

## License

Apache-2.0; see [LICENSE](../LICENSE) and [NOTICE](../NOTICE) at the repository root. The release zip carries both at its root.

Contributing: [docs/modelica/CONTRIBUTING.md](../docs/modelica/CONTRIBUTING.md).
Originally developed as CogniPilot/modelica_models.
