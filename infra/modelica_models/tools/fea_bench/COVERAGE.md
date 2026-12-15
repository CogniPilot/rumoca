# OpenJFEM validation benchmark coverage

Scope is OpenJFEM `010de94a81ef92e822404dd8467a87a68df564e1`. The table covers 59 completed analyses and one partial diagnostic. Four static ACA01 meshes have paired CPU timings. ACA02, ACA05 and the one-element MYSTRAN buckling case have checked OpenJFEM, Rumoca CPU and Rumoca WebGPU results. A paired timing requires verified numerical outputs on the same problem and measurements from both tools under the same protocol. Use each published deck with the separate, pinned OpenJFEM runner. [OpenJFEM case inventory](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/blob/010de94a81ef92e822404dd8467a87a68df564e1/validation/CASE_INVENTORY.csv) · [Validation protocol and reference classifications](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/blob/010de94a81ef92e822404dd8467a87a68df564e1/validation/VALIDATION_SUMMARY.md)

| Published case | Analyses | Match before timing | Rumoca status |
| --- | ---: | --- | --- |
| ACA01 static slender cantilever | 4 | Signed tip displacement, section rotation and clamp reaction | Paired CPU data measured at 4, 8, 16 and 32 elements. Standard browser widget solves and plots the beam. |
| ACA01 cantilever vibration | 4 | Four frequencies and eigenpair residuals on the same meshes | Needs beam mass and generalized modal solve. |
| ACA02 shear-flexible cantilever | 5 | Signed nodal displacement and section rotation with specified shear area, plus support force and moment | `Rumoca.FEA.StaticCantilever` passed three-way checks at 1, 2, 4, 8 and 16 elements over 31 changed loads. Its prepared updates use a separate timing protocol. |
| ACA03 cross-ply buckling | 5 | First six load factors and mode shapes | Needs laminate stiffness and geometric stiffness eigenproblem. |
| ACA04 cross-ply vibration | 5 | First six frequencies and shapes; the screenshot uses the 64×64 deck | Needs laminate stiffness, mass and generalized modal solve. |
| ACA05 finite-strain membrane | 16 | Signed axial and transverse displacement at every vertex and clamp reaction | The [homogeneous membrane model](../../../../examples/models/ACA05.mo) passed all four stretches on each of four meshes. It evaluates the homogeneous plane-stress solution on the mesh. OpenJFEM solves the full nonlinear shell decks. |
| BA_cylinder_axial_buckling | 2 | Qualified cylindrical strip buckling; keep the additional partial diagnostic visible | Needs curved shell geometric stiffness and buckling extraction. |
| CRM_wingbox_modal | 1 | First five frequencies against historical regression values | Needs shell, connections, mass and modal solve. |
| MH_curved_beam_in_plane | 1 | Tip displacement versus published target; upstream coarse error exceeds tolerance | Needs curved shell and same coarse mesh. |
| MH_curved_beam_refined | 1 | Same displacement on the refined curved specimen | Needs curved shell. |
| MH_hemispherical_shell | 3 | Observed displacement on three published meshes | Needs curved shell and matching loads/constraints. |
| MH_pinched_cylinder | 1 | Pinch displacement; upstream coarse error exceeds tolerance | Needs curved shell and same coarse mesh. |
| MH_pinched_cylinder_refined | 1 | Same displacement on the refined cylinder | Needs curved shell. |
| MH_scordelis_lo | 3 | Roof-edge displacement on three published meshes | Needs curved shell under distributed load. |
| MH_twisted_beam_in_plane | 1 | Tip displacement in the load direction | Needs twisted shell geometry. |
| MH_twisted_beam_out_of_plane | 1 | Tip displacement in the load direction | Needs twisted shell geometry. |
| MYSTRAN_sol101_simple | 1 | Displacement against historical patch regression | Needs quadrilateral plate/shell stiffness and equivalent typed loads. |
| MYSTRAN_sol105_buckling | 1 | First discrete buckling factor and normalized free-end slope, with an Euler continuum reference | The [one-element cantilever model](../../../../examples/models/CantileverBuckling.mo) reproduced the first discrete mode on Rumoca CPU and WebGPU. |
| TG_plate_uniaxial_buckling | 1 | First plate buckling factor against analytical reference | Needs plate geometric stiffness and buckling extraction. |
| CRM_uCRM9_published | 2 | Same 21 tip-node displacements and 20 modal frequencies. Keep the author’s unlabeled scalar separate. | Needs anisotropic shell stiffness, original mass, rigid/multipoint constraints and sparse solvers. |
| **Total** | **59** | **One additional partial diagnostic** | **4 paired ACA01 CPU timing rows and 22 further three-way numerical comparisons.** |

See the [ACA01 timing results](./README.md#historical-cpu-benchmark), the [ACA02 Rumoca scenario](../../../../examples/simulation/rumoca-scenario.aca02.toml) and the [published ACA02 decks](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/tree/010de94a81ef92e822404dd8467a87a68df564e1/validation/cases/ACA02).

## User guide examples

The FEA chapter starts with the [interactive ACA01 cantilever](../../../../docs/user-guide/src/fea/aca01.md). The second planned example is the published full-scale uCRM-9 wingbox, once Rumoca reproduces the specified structural results. The other validation cases belong in the benchmark table.

For each guide example, verify the default run and a meaningful input change in a normal browser using the editable Modelica, simulation and plot controls. Display computed fields or label stored illustrations. Report browser CPU and GPU paths independently from the Nix benchmark. Retain per-deck counts, tolerance, signed outputs, timing phases, compiler and runtime revisions, and command receipts with the benchmark.
