within Rumoca.LieGroups.SE23;
package Generic "SE_2(3) parameterized by a replaceable SO(3) representation"
  replaceable package Rotation = LieGroups.SO3.Representations.Quaternion
    annotation(Documentation(info="<html>
<p>Both the position and the velocity in
<a href=\"modelica://Rumoca.LieGroups.SE23.Generic.Element\">Element</a> use the same
orientation. The default
<a href=\"modelica://Rumoca.LieGroups.SO3.Representations.Quaternion\">Quaternion</a>
can be replaced by a package implementing
<a href=\"modelica://Rumoca.LieGroups.SO3.Interfaces.PartialRotation\">PartialRotation</a>.
To compare different representations, compare the leading 3 by 3 blocks returned by
<a href=\"modelica://Rumoca.LieGroups.SE23.Generic.to_Matrix\">to_Matrix</a>.</p>
</html>"))
    constrainedby LieGroups.SO3.Interfaces.PartialRotation;
  annotation(Documentation(info="<html>
<p>In a product, the left orientation rotates both the right position and the right
velocity before addition. Choose compatible units for each pair, for example metres
and m/s. The operation composes states without advancing time.</p>
</html>"));
end Generic;
