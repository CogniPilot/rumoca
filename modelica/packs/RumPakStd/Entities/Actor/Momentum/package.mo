within RumPakStd.Entities.Actor;
package Momentum "Parametric kinematic people using the Momentum Human Rig"
  extends Modelica.Icons.Package;
  constant Integer nIdentity=45, nExpression=72;
  constant Real restHeight(unit="m")=1.7252101 "MHR v1.2.2 LOD 4 crown above the sole plane";
  annotation(Documentation(info="<html>
<p>For each vertex,
<a href=\"modelica://RumPakStd.Entities.Actor.Momentum.SurfaceSample\">SurfaceSample</a>
combines 45 identity weights and 72 expression weights with 117 rows of three displacements.
Interpret positions in the Y-up rest frame and clothing depth in metres.</p>
</html>"));
end Momentum;
