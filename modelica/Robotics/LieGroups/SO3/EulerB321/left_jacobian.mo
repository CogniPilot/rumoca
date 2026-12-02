within Robotics.LieGroups.SO3.EulerB321;
function left_jacobian "Map spatial angular velocity to B321 Euler rates"
  input Real element[3];
  output Real J[3, 3];
algorithm
  J := Robotics.LieGroups.SO3.EulerB321.right_jacobian(element)
    * Robotics.LieGroups.SO3.EulerB321.to_DCM(element);
end left_jacobian;
