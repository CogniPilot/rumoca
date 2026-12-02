# RML, the rumoca Modelica library

Vendor independent: plain standard Modelica, usable from any tool. It holds two
libraries:

- **Numerics**: numerical methods, such as linear solves, polynomials and
  optimization.
- **Robotics**: models and algorithms for vehicles and robots, built on
  Numerics.

## Use them

With rumoca, put this directory on `MODELICAPATH`, next to the Modelica Standard
Library, which some Robotics packages use:

```sh
export MODELICAPATH=/path/to/rumoca/modelica:/path/to/ModelicaStandardLibrary
rumoca sim Example.mo --model Example --t-end 1 --output example.html
```

Neither library is built into rumoca; use them from `MODELICAPATH`.

With OpenModelica, load the library from a script:

```modelica
loadFile("/path/to/rumoca/modelica/Numerics/package.mo");
loadFile("/path/to/rumoca/modelica/Robotics/package.mo");
```

`Example.mo`:

```modelica
model Example
  import Numerics.LinearAlgebra.solve;
  Real x[2, 1] = solve([2, 0; 0, 4], [1 + time; 1]);
end Example;
```

## Packages

| Numerics | |
|---|---|
| `LinearAlgebra` | Dimension-generic numerical linear algebra for estimation and control |
| `MathUtilities` | General scalar and array math utilities |
| `Optimization` | Convex optimization primitives for contact and control |
| `Polynomials` | Dimension-generic polynomial construction and analysis |

| Robotics | |
|---|---|
| `Avionics` | Sensor and navigation contracts |
| `Collision` | Rigid-shape queries and balanced contact wrenches |
| `Control` | Reusable control algorithms |
| `Estimation` | Aided inertial filters and delayed fusion |
| `Geodesy` | Local-frame and geodetic conversion helpers |
| `LieGroups` | Lie group library for rigid body mechanics |
| `Marine` | Surface and submerged marine vehicle simulation |
| `Meshing` | Three-dimensional finite-volume meshes for closed triangulated solids |
| `MultiBodyLie` | Multibody mechanics on articulated-body connectors |
| `NeuralNetworks` | Shape-static neural-network inference primitives |
| `Planning` | Path and trajectory planning algorithms |
| `RigidBody` | Reusable rigid-body dynamics |
| `SLAM` | Visual inertial localization, mapping and loop closure |
| `Tests` | Assertion-based tests for the Robotics packages |
| `Vehicles` | Reusable vehicle models and named vehicle configurations |
| `Vision` | Calibrated visual acquisition, matching and registration |

Each package documents its own classes.

## License

Apache-2.0; see [LICENSE](LICENSE) and [NOTICE](NOTICE).

Contributing: [docs/modelica/CONTRIBUTING.md](../docs/modelica/CONTRIBUTING.md).
Originally developed as CogniPilot/modelica_models.
