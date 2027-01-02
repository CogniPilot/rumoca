within Rumoca.LieGroups.SE3;
package Generic "SE(3) parameterized by a replaceable SO(3) representation"
  replaceable package Rotation = LieGroups.SO3.Representations.Quaternion
    annotation(Documentation(info="<html>
<p>This replaceable package determines the type of the rotation field in
<a href=\"modelica://Rumoca.LieGroups.SE3.Generic.Element\">Element</a>. Its default
<a href=\"modelica://Rumoca.LieGroups.SO3.Representations.Quaternion\">Quaternion</a>
stores the scalar first. For a representation-independent check, use
<a href=\"modelica://Rumoca.LieGroups.SE3.Generic.to_Matrix\">to_Matrix</a>. Changing
the rotation alone should leave the translation in column 4 unchanged.</p>
</html>"))
    constrainedby LieGroups.SO3.Interfaces.PartialRotation;
  annotation(Documentation(info="<html>
<p>The <code>Element</code> record separates the position vector from the orientation.
The default rotation uses a quaternion. To change the representation, redeclare
<code>Rotation</code> with a package satisfying
<a href=\"modelica://Rumoca.LieGroups.SO3.Interfaces.PartialRotation\">PartialRotation</a>.
Keep position units consistent across poses.</p>
</html>"));
end Generic;
