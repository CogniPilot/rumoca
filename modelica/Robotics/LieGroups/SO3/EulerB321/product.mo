within Robotics.LieGroups.SO3.EulerB321;
function product "B321 Euler-coordinate group product"
  input Real left[3];
  input Real right[3];
  output Real result[3];
algorithm
  result := Robotics.LieGroups.SO3.Euler.from_Matrix(
    Robotics.LieGroups.SO3.Euler.to_Matrix(left,
      {Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x}, true)
    * Robotics.LieGroups.SO3.Euler.to_Matrix(right,
      {Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x}, true),
    {Robotics.LieGroups.SO3.Euler.Axis.z, Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.x}, true);
end product;
