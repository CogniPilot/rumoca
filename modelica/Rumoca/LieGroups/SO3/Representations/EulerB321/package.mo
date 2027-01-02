within Rumoca.LieGroups.SO3.Representations;
package EulerB321 "Body-fixed Z-Y-X Euler representation"
  extends LieGroups.SO3.Representations.Euler(
    sequence={LieGroups.SO3.Euler.Axis.z,
              LieGroups.SO3.Euler.Axis.y,
              LieGroups.SO3.Euler.Axis.x},
    bodyFixed=true);
  annotation(Documentation(info="<html>
<p>This specialization fixes the axes to moving z, y and x. Store yaw, pitch and roll in
that order. Use matrix conversion to compare equivalent angle triples near a change of
branch.</p>
</html>"));
end EulerB321;
