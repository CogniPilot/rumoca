# Choosing a mesh for flow through narrow passages

A doorway jet depends on the open area and the shape of the lip. A wall layer needs short cells across the wall normal. A separated wake needs resolution downstream, potentially several body lengths away from the nearest surface. These are three different sizing decisions.

| Method | What it resolves | Consequence for a flooded passage |
| --- | --- | --- |
| Geometry-adaptive Cartesian cells | Aftosmis, Berger and Melton separate wetted-surface construction from hierarchical volume refinement. A hierarchy keeps undisturbed water inexpensive. | Check the classified opening before solving. A staircase approximation can change its effective area. The paper's inviscid applications do not validate a viscous doorway flow. [Aftosmis et al., 1998](https://doi.org/10.2514/2.464) |
| Castellation, snapping and layers | OpenFOAM uses different controls for local surface refinement, a target number of cells across detected gaps, snapping and wall layers. | Compare achieved cross-sections and layer coverage. A requested level alone says little about the cells that survive at a concave corner. [OpenFOAM castellation guide](https://doc.openfoam.com/2306/tools/pre-processing/mesh/generation/snappyhexmesh/castellation/) |
| Advancing wall layers | Pirzadeh grows anisotropic cells from the wall. Jeong, Park and Jeong apply advancing layers to trimmed hex meshes and evaluate a marine propeller. | Choose the first wall spacing for the turbulence treatment. Limit layer growth where opposing fronts approach each other. Check positive volumes and remaining flow area. [Pirzadeh, 1993](https://ntrs.nasa.gov/citations/19930063241) · [Jeong et al., 2023](https://doi.org/10.3390/jmse11020454) |
| Constrained Delaunay tetrahedra | Robust constrained tetrahedralization preserves prescribed facets of valid piecewise-linear input. | Attractive for complicated openings when the solver supports unstructured connectivity. It requires a valid input complex and a separate strategy for viscous resolution. [Constrained Delaunay Tetrahedrization, 2023](https://arxiv.org/abs/2309.09805) |

## What Rumoca's Cartesian refinement implements

The input is a closed triangulated surface. Each candidate cell is tested against the actual facet. The test uses the three box directions, the triangle normal and the nine triangle-edge/box-axis cross products. Projection intervals are prepared once per triangle and cell size. This avoids tagging empty corners of a sloping triangle's bounding box. The projection calculation is an independent Modelica implementation of the separating-axis test described by Akenine-Möller. [Fast 3D Triangle-Box Overlap Testing, 2001](https://doi.org/10.1080/10867651.2001.10487535)

The gap rule counts connected fluid intervals bounded by solids on each Cartesian scanline and asks for sufficient refinement across each interval. Its inputs are the classified geometry and a desired number of cells. It uses the existing maximum refinement level. Sub-cell openings can disappear during classification. An oblique gap can be narrower than any axial width measured by this rule. For a rotated or curved passage, measure actual cross-sections normal to its path. The algorithm here uses original Modelica source distributed under the [library's Apache License 2.0](../../modelica/LICENSE). OpenFOAM is an independent reference implementation for comparison.

## Acceptance before predicting gusts

1. Compare each intended flow path with the input surface. Measure bottleneck area and verify connectivity from exterior to interior and back. Include a rotated slot and a sealed control in regression cases.
2. Inspect the exported volume after snapping and layer insertion. Measure wall distance, layer coverage, cell volumes, skewness and open cross-sectional area. Render cell boundaries from the solver's actual mesh.
3. Place probes in the opening, separated shear layer and downstream compartment. Check flux balance and vary domain size to detect outlet influence.
4. Refine mesh and time step independently. After startup, compare passage flux, velocity fluctuations, gust-duration distributions and peak statistics over matched sampling windows. Compare against measured flow when available. A time-averaged velocity recording alone cannot recover these statistics. [NASA verification assessment](https://www.grc.nasa.gov/www/wind/valid/tutorial/verassess.html)

The Cartesian methods expose `finestWallBand` in units of the finest cell width. For example, four widths at a 0.0625 m pitch request a 0.25 m band along the triangulated walls, including interior walls. A parent splits when its box, expanded by the padding along the grid axes, intersects a facet. The resulting band can extend further at oblique surfaces and where whole parents split. This controls local isotropic resolution. Wall-normal prism thickness, turbulence treatment and grid convergence require separate choices.
