within Robotics.LieGroups.SO3.EulerB321;
function to_DCM "B321 Euler coordinates to DCM"
  input Real element[3];
  output Real R[3, 3];
algorithm
  R := Robotics.LieGroups.SO3.Euler.to_Matrix(element,
    {Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x}, true);
end to_DCM;
