within Robotics.LieGroups.SO3.Euler;
function from_Quat "Scalar-first Hamilton quaternion to Euler angles"
  input Real q[4];
  input Robotics.LieGroups.SO3.Euler.Axis sequence[3];
  input Boolean bodyFixed = true;
  output Real angles[3];
algorithm
  angles := Robotics.LieGroups.SO3.Euler.from_Matrix(
    Robotics.LieGroups.SO3.Quat.to_DCM(q), sequence, bodyFixed);
end from_Quat;
