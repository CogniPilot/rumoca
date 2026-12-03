within Rumoca.CFD;
package FiniteVolume "Conservative face transport and pressure projection on stationary polyhedral meshes"
  annotation(Documentation(info="<html><p>Internal face flux is positive from owner to neighbour.
Boundary flux is positive outward. Indices start at one and a zero neighbour marks a boundary.
Use <a href='modelica://Rumoca.CFD.FiniteVolume.fixedBoundaryFlow'>fixedBoundaryFlow</a> for a complete prescribed-boundary solve.
The transport, projection and curl functions can also be called independently with arrays from any mesher.</p></html>"));
end FiniteVolume;
