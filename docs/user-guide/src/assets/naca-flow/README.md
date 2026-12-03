# NACA section flow

The browser worker runs the artificial-compressibility stencil from `Rumoca.CFD.ArtificialCompressibility2D`. The checked-in WebAssembly comes from the Modelica examples `FlowCell.mo` and `SectionMask.mo` and the C grid driver in `examples/optimization/naca_cruise`. Rebuild it with `build_flow.sh` in that directory. The simulation sources, JavaScript visualization and generated module are distributed under the repository's Apache-2.0 license.
