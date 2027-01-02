within Rumoca.Meshing;
package Flow = CFD.FiniteVolume "Compatibility name for finite-volume operators"
  annotation(Documentation(info="<html>
<p>The name <code>Rumoca.Meshing.Flow</code> refers to
<a href=\"modelica://Rumoca.CFD.FiniteVolume\">FiniteVolume</a>. Use
<a href=\"modelica://Rumoca.Meshing.Examples.FlowAroundCube\">FlowAroundCube</a> to see
how a mesh is built and checked. For a flow calculation,
<a href=\"modelica://Rumoca.CFD.FiniteVolume.fixedBoundaryFlow\">fixedBoundaryFlow</a>
also needs the face connectivity, wall flags, prescribed velocities and time step.
Generating the mesh alone gives no velocity field.</p>
</html>"));
