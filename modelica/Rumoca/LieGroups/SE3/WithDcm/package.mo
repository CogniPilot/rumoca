within Rumoca.LieGroups.SE3;
package WithDcm
  extends LieGroups.SE3.Generic(
    redeclare package Rotation = LieGroups.SO3.Representations.Dcm);
  annotation(Documentation(info="<html>
<p>Store the orientation in <code>rotation.R</code> as an orthonormal matrix with
determinant +1. The upper left block of the homogeneous matrix holds that rotation and
its last column holds the translation followed by 1.</p>
</html>"));
end WithDcm;
