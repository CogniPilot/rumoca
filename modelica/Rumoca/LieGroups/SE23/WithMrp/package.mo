within Rumoca.LieGroups.SE23;
package WithMrp
  extends LieGroups.SE23.Generic(
    redeclare package Rotation = LieGroups.SO3.Representations.Mrp);
  annotation(Documentation(info="<html>
<p>The last three entries of a tangent vector are rotation coordinates. The exponential
map uses them to transform both the position and velocity increments and stores the
resulting orientation in modified Rodrigues parameters. See
<a href=\"modelica://Rumoca.LieGroups.SO3.Mrp\">Mrp</a> for the principal chart
boundary.</p>
</html>"));
end WithMrp;
