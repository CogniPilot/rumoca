within Rumoca.LieGroups.SE3;
package WithQuaternion
  extends LieGroups.SE3.Generic(
    redeclare package Rotation = LieGroups.SO3.Representations.Quaternion);
  annotation(Documentation(info="<html>
<p>Use this specialization for a position vector and a scalar-first quaternion in
<code>rotation.q</code>. A pose has seven stored numbers but its logarithm has six
entries, with translation coordinates first. For a flat array interface see
<a href=\"modelica://Rumoca.LieGroups.SE3.Quat\">Quat</a>.</p>
</html>"));
end WithQuaternion;
