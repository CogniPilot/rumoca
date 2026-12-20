# Incompressible flow on a snapped polyhedral mesh

A flooded compartment and its doorway share the same fluid. A useful solution must conserve the discharge through the opening and resolve changes in velocity over time. A visually plausible instantaneous velocity plot establishes neither requirement.

## Choice of discretization

| Method | Consequence for this mesh |
| --- | --- |
| Face-flux finite volumes with pressure projection | A subface at a refinement transition has one flux with opposite signs in the two incident cells. Cell-centred momentum and pressure keep storage small. On skewed meshes the face-normal pressure gradient needs a non-orthogonal correction for accuracy. OpenFOAM's transient pressure–velocity coupling and correction loops are a relevant reference. [CFD Direct](https://doc.cfd.direct/notes/cfd-general-principles/transient-solution-controls) |
| Face-based artificial compressibility | Milani, Bonelle and Ern tested splitting methods on general polyhedral meshes. They provide an alternative to a coupled saddle-point system. For transient jets, compare both the pressure error and the physical time step needed at a given error. [Paper](https://arxiv.org/abs/2105.00914) |
| Hybrid high-order methods | Castañón Quiroz and Di Pietro obtain pressure robustness and a Reynolds-semi-robust error estimate on polytopal meshes. Face and cell polynomial unknowns offer an option when first-order transport damps recirculation too strongly. Compare cost per resolved shedding period at matched probe error. [Paper](https://doi.org/10.1016/j.cma.2024.117660) |

## Sparse baseline in CFD.FiniteVolume

For an oriented internal face, let B have a +1 in the owner's row and a −1 in the neighbour's. The pressure product is B diag(g) Bᵀ, where g is the squared face area divided by the dot product of the area vector and cell-centre displacement. Each internal face supplies one positive weight. The solver applies this product directly with the owner and neighbour arrays. Conjugate gradients uses a cached inverse diagonal and reports the true residual recomputed from corrected fluxes. Each closed fluid component has a free pressure offset and needs balanced prescribed boundary flux. An isolated cell may have a zero diagonal.

Stationary impermeable walls have identically zero normal volume flux. They supply no coefficient to the pressure product. They retain a viscous momentum contribution at no-slip boundaries. Fluid at rest on an internal face can start moving and its coupling stays in the graph. Volumes, face metric, interpolation weights and the preconditioner are invariant between time steps on a fixed mesh. The iterative solver uses dense vector reductions and elementwise updates over cells, with sparse gathers and scatters over internal faces.

The face traversal currently has shared-cell writes. A parallel backend needs a race-free gather over cell-to-face adjacency, atomics, or face coloring. Keep geometry and solver work vectors resident across iterations and measure reductions and indirect memory traffic before selecting a layout. Giles and colleagues compare coloring and staging for indirect unstructured kernels on GPUs. [OP2 paper](https://people.maths.ox.ac.uk/gilesm/files/JPDC-OP2.pdf)

## Applicability and validation

The baseline uses first-order upwind transport, explicit molecular viscosity, prescribed outer normal flux and two-point diffusion. These choices give a conservation reference. Strongly non-orthogonal faces can bias the two-point gradient. First-order diffusion can attenuate transient jets even when continuity is excellent. The model has no turbulence closure or wall function. Jacobi preconditioning is a baseline for comparing mesh-aware multigrid as cell sizes diverge.

Before using a field to evaluate vehicle navigation, verify a skew-mesh manufactured flow and a channel with known discharge, then compare a doorway probe and passage discharge against a transient reference using identical geometry, inflow and fluid properties. Check three resolutions, time-step sensitivity, downstream extent, and sufficiently long stationarity of mean, RMS and spectra. Record solve time, iteration count, peak memory and true mass imbalance together with those errors.
