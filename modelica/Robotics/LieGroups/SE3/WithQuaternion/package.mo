within Robotics.LieGroups.SE3;
package WithQuaternion
  extends Robotics.LieGroups.SE3.Generic(
    redeclare package Rotation = Robotics.LieGroups.SO3.Representations.Quaternion);
end WithQuaternion;
