within Rumoca.LieGroups.SE23;
package WithEulerB321
  extends LieGroups.SE23.Generic(
    redeclare package Rotation = LieGroups.SO3.EulerSequences.B321);
  annotation(Documentation(info="<html>
<p>The angular part of the record holds yaw, pitch and roll. Compare states using their
matrices if a change in angle branch obscures the difference. In the matrix
representation the first three rows hold velocity in column 4 and position in column
5.</p>
</html>"));
end WithEulerB321;
