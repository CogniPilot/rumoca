within Robotics.LieGroups.SO3.EulerB321;
function inverse "B321 Euler-coordinate group inverse"
  input Real element[3];
  output Real result[3];
protected
  Real R[3, 3];
algorithm
  R := Robotics.LieGroups.SO3.Euler.to_Matrix(element,
    {Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x}, true);
  result := Robotics.LieGroups.SO3.Euler.from_Matrix(transpose(R),
    {Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x}, true);
end inverse;
