within Robotics.LieGroups.SO3.Representations;
package EulerB321 "Body-fixed Z-Y-X Euler representation"
  extends Robotics.LieGroups.SO3.Representations.Euler(
    sequence={Robotics.LieGroups.SO3.Euler.Axis.z,
              Robotics.LieGroups.SO3.Euler.Axis.y,
              Robotics.LieGroups.SO3.Euler.Axis.x},
    bodyFixed=true);
end EulerB321;
