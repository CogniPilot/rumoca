<!-- SPDX-License-Identifier: Apache-2.0 -->

# Rumoca.FEA

Finite-element functions for structural analysis in Modelica. The current
implementation provides small-deflection, linear static bending of a straight,
slender cantilever.

## Cantilever

Use `Rumoca.FEA.cantilever` for an Euler–Bernoulli beam with a fixed root, piecewise
constant bending stiffness and a transverse load that is uniform within each
element. The beam coordinate increases from the clamp to the tip. Positive
transverse load, tip force and displacement share the same direction. Rotation
is the slope of the displacement along the beam.

| Argument | Extent | SI unit |
|---|---:|---|
| `length` | `n` elements | m |
| `rigidity` (`EI`) | `n` elements | N·m² |
| `load` | `n` elements | N/m |
| `tipForce` | scalar | N |
| `displacement` | `n + 1` nodes | m |
| `rotation` | `n + 1` nodes | rad |
| `rootMoment` | `n` elements | N·m |

Supply at least one element with positive length and stiffness. Element `e`
joins nodes `e` and `e + 1`. Node 1 has zero displacement and rotation. The
returned `rootMoment[e]` is the element's inboard section moment. The external
clamp reaction moment is `-rootMoment[1]`.

### Formulation

The two-node element interpolates displacement and slope with cubic Hermite
basis functions. It integrates the curvature terms at constant `EI` to obtain
the stiffness and integrates the uniform load against the same basis for
equivalent nodal forces and moments. Each element contributes to the shared
nodal equations by direct stiffness assembly. [TU Delft beam derivation](https://teachbooks.tudelft.nl/computational-modelling/structural_linear/euler_bernouilli.html) · [Turner, Clough, Martin and Topp, 1956](https://doi.org/10.2514/8.3664)

Eliminating the two clamped degrees of freedom leaves `2n` free degrees of
freedom. The symmetric stiffness uses a lower band with three subdiagonals and
is solved by the Modelica Cholesky routine `Rumoca.LinearAlgebra.solveBandedSPD`.
The banded Cholesky method is also described in the LAPACK reference.
[LAPACK DPBSV](https://netlib.org/lapack/explore-html/de/dd7/group__pbsv_gab8d9e8eb2f3ce7452ed88c8f54f24cd7.html)

### Reproduce ACA01

Run the example from the repository root with the native Rumoca CLI.

```bash
rumoca sim -c examples/simulation/rumoca-scenario.aca01.toml -o aca01.csv
```

For constant `EI` and a tip force `F`, the analytical outputs are
`tipDisplacement = F L³ / (3 EI)`, `tipRotation = F L² / (2 EI)` and external
clamp reaction `−F L`. With `L = 2 m`, `E = 70 GPa`,
`I = 3.33333333333 × 10⁻⁹ m⁴` and `F = +0.1 N`, the values are
`+1.142857 mm`, `+0.857143 mrad` and `−0.200000 N·m`. The interactive example
lets you change the tip force and inspect the resulting displacement.
[Modelica example](../../../examples/models/ACA01.mo) · [Interactive guide](../../../docs/user-guide/src/fea/aca01.md)

### Benchmark provenance

The paired ACA01 study uses the published OpenJFEM SOL 101 decks at four mesh
sizes. Its executable runner records the input revisions, Julia package
environment, signed outputs and timing boundaries. [OpenJFEM ACA01 case](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/tree/010de94a81ef92e822404dd8467a87a68df564e1/validation/cases/ACA01) · [Reproducible benchmark](../../../infra/modelica_models/tools/fea_bench/README.md)

## Reference cases in development

### ACA04 laminated plate vibration

The nominal SOL 103 reference is a 0.6 m by 0.4 m symmetric `[0/90/90/0]`
laminate with a total thickness of 2 mm. The published case specifies ply
angles in degrees, elastic moduli in Pa and density in kg/m³. All four edges
restrain transverse displacement and leave the two bending rotations free.
The deck also constrains drilling rotation at every grid, in-plane `ux` along
`x = 0`, and `uy` at the origin. This is a free-vibration case with zero applied
load. Compare the six lowest frequencies in Hz against the simply supported
Navier solution. The first analytical frequency is 35.029314 Hz. The reference
assumes a thin plate with negligible transverse shear and no independent rotary
inertia. Record both the frequency errors and eigenpair residuals for solver
results. [ACA04 case definition](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/blob/010de94a81ef92e822404dd8467a87a68df564e1/validation/cases/ACA04/case_definition.json) · [Nettles, *Basic Mechanics of Laminated Composite Plates*](https://ntrs.nasa.gov/citations/19950009349) · [Leissa, *Vibration of Plates*](https://ntrs.nasa.gov/citations/19700009156)

### uCRM-9 wingbox

The published coarse right wingbox has 23,738 structural grids and 25,055
quadrilateral shells. The structural cases retain the original grid IDs,
panel properties, root and side-of-body restraints, rigid connections and mass
distribution. The SOL 101 cruise case applies the supplied fixed aerodynamic
forces and gravity. Compare vertical displacement in metres at all 21 tip-rib
grids. The authors provide a 2.5239 m tip reference without identifying the
observation grid. The SOL 103 case compares 20 natural frequencies in Hz. The pinned
OpenJFEM case contains the source wrapper, its reproduction command and the
author workbook values. [Pinned structural case](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/tree/010de94a81ef92e822404dd8467a87a68df564e1/validation/cases/CRM_uCRM9_published) · [Brooks, Kenway and Martins, 2018](https://doi.org/10.2514/1.J056603) · [Original uCRM-9 dataset](https://data.mendeley.com/datasets/gpk4zn73xn/1)

For each new Rumoca example, link the Modelica inputs and run command, and record
the formulation, assumptions, units, boundary conditions and result checks.
[Benchmark coverage inventory](../../../infra/modelica_models/tools/fea_bench/COVERAGE.md)

## Source and data licensing

Rumoca’s implementation, examples and documentation use Apache-2.0. The
benchmark runs OpenJFEM from a separate, pinned AGPL-3.0 checkout. The uCRM-9
original data has its own CC BY 4.0 license and attribution to Timothy R. Brooks,
Gaetan G. W. Kenway and Joaquim R. R. A. Martins. A viewer or importer that
distributes a derived mesh must carry that attribution, link the data license
and describe changes to the original. [Rumoca license](../../../LICENSE) · [OpenJFEM license](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/blob/010de94a81ef92e822404dd8467a87a68df564e1/LICENSE) · [uCRM data license and attribution](https://data.mendeley.com/datasets/gpk4zn73xn/1)
