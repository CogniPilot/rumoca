# OpenJFEM validation benchmark coverage

Scope is OpenJFEM `010de94a81ef92e822404dd8467a87a68df564e1`. Its inventory records 19 case folders, 59 completed analyses and one partial diagnostic. Four static ACA01 analyses have fresh paired timings. The other 55 need equivalent Rumoca models and solvers before reporting paired speed. Use each published deck with the separate, pinned OpenJFEM runner. A timing row requires verified numerical outputs on the same problem. The case identifiers below map directly to the pinned inventory. [OpenJFEM case inventory](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/blob/010de94a81ef92e822404dd8467a87a68df564e1/validation/CASE_INVENTORY.csv) · [Validation protocol and reference classifications](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/blob/010de94a81ef92e822404dd8467a87a68df564e1/validation/VALIDATION_SUMMARY.md)

| Published case | Analyses | Match before timing | Rumoca status |
| --- | ---: | --- | --- |
| ACA01 static slender cantilever | 4 | Signed tip displacement, section rotation and clamp reaction | Paired CPU data measured at 4, 8, 16 and 32 elements. Standard browser widget solves and plots the beam. |
| ACA01 cantilever vibration | 4 | Four frequencies and eigenpair residuals on the same meshes | Needs beam mass and generalized modal solve. |
| ACA02 shear-flexible cantilever | 5 | Tip displacement and rotation with specified shear area | Needs Timoshenko element. |
| ACA03 cross-ply buckling | 5 | First six load factors and mode shapes | Needs laminate stiffness and geometric stiffness eigenproblem. |
| ACA04 cross-ply vibration | 5 | First six frequencies and shapes; the screenshot uses the 64×64 deck | Needs laminate stiffness, mass and generalized modal solve. |
| ACA05 finite-strain membrane | 16 | Membrane stress and displacement over four stretches and four meshes | Needs finite-strain plane-stress residual and consistent tangent. |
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
| MYSTRAN_sol105_buckling | 1 | First buckling factor against Euler reference | Needs beam geometric stiffness. |
| TG_plate_uniaxial_buckling | 1 | First plate buckling factor against analytical reference | Needs plate geometric stiffness and buckling extraction. |
| CRM_uCRM9_published | 2 | Same 21 tip-node displacements and 20 modal frequencies. Keep the author’s unlabeled scalar separate. | Needs anisotropic shell stiffness, original mass, rigid/multipoint constraints and sparse solvers. |
| **Total** | **59** | **One additional partial diagnostic** | **4 paired CPU timings so far.** |

See the [ACA01 timing results](./README.md#cpu-benchmark) and the [interactive guide example](../../../../docs/user-guide/src/fea/aca01.md).

## Browser acceptance for each example

Embed each qualified Rumoca model in the FEA chapter with the existing editable Modelica, Simulate and plot controls. Open the published page in a normal browser and verify a default run and a meaningful input change. Aesthetic views show the actual computed fields or explicitly labelled stored illustrations. Report the browser CPU and GPU paths independently from the Nix benchmark. The public guide links to the FEA library benchmark table and runner. Retain per-deck counts, tolerance, signed outputs, timing phases, compiler/runtime revisions and command receipts with the benchmark.
