within Rumoca;
package CFD "Computational fluid dynamics for volume meshes and lifting surfaces"
  annotation(Documentation(info="<html>
<p>Use <a href='modelica://Rumoca.CFD.FiniteVolume'>FiniteVolume</a> for transport and pressure projection on a fluid volume.
Use <a href='modelica://Rumoca.CFD.VortexLattice'>VortexLattice</a> for attached incompressible flow on thin lifting surfaces.
<a href='modelica://Rumoca.CFD.UnsteadyVortexLattice'>UnsteadyVortexLattice</a> also sheds and convects wake rings.</p>
<p><a href='modelica://Rumoca.CFD.bladeElementForce'>bladeElementForce</a> integrates sectional lift and drag from local velocity, density, area and supplied polar coefficients. It can be used for air or water.</p>
<p><a href='modelica://Rumoca.CFD.sourcePanelPressure'>sourcePanelPressure</a> estimates the pressure coefficient on a closed nonlifting body. <a href='modelica://Rumoca.CFD.ArtificialCompressibility2D'>ArtificialCompressibility2D</a> advances a two-dimensional viscous section flow on a Cartesian grid.</p>
<p>Supply fluid properties in SI units. Geometry, boundary conditions and operating points belong to the calling model.</p>
</html>"));
end CFD;
