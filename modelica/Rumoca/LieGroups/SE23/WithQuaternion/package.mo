within Rumoca.LieGroups.SE23;
package WithQuaternion
  extends LieGroups.SE23.Generic(
    redeclare package Rotation = LieGroups.SO3.Representations.Quaternion);
  annotation(Documentation(info="<html>
<p>The identity has zero position, zero velocity and a unit scalar-first quaternion in
<code>rotation.q</code>. Use the nine-entry tangent vector for a local perturbation.
Its final three components describe a rotation increment in radians.</p>
</html>"));
end WithQuaternion;
