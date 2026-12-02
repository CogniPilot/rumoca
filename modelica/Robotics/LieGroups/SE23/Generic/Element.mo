within Robotics.LieGroups.SE23.Generic;
record Element "SE_2(3) element with replaceable rotation coordinates"
  Real position[3];
  Real velocity[3];
  Rotation.Orientation rotation;
end Element;
