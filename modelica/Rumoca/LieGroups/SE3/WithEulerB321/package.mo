within Rumoca.LieGroups.SE3;
package WithEulerB321
  extends LieGroups.SE3.Generic(
    redeclare package Rotation = LieGroups.SO3.EulerSequences.B321);
  annotation(Documentation(info="<html>
<p>The pose stores yaw, pitch and roll in radians in <code>rotation.angles</code>.
Composition rotates the second translation with the first pose's orientation. Adding
angle triples component by component would miss that coupling.</p>
</html>"));
end WithEulerB321;
