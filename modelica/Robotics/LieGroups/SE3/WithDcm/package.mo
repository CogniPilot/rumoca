within Robotics.LieGroups.SE3;
package WithDcm
  extends Robotics.LieGroups.SE3.Generic(
    redeclare package Rotation = Robotics.LieGroups.SO3.Representations.Dcm);
end WithDcm;
