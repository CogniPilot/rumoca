within Robotics.LieGroups.SO2;
function adjoint "SO(2) adjoint"
  input Real angle;
  output Real Ad[1, 1];
algorithm
  Ad[1, 1] := 1.0;
end adjoint;
