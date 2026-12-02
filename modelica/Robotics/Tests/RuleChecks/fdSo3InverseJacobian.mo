within Robotics.Tests.RuleChecks;
function fdSo3InverseJacobian
  "Central difference of SO(3) inverse, right-trivialized on both sides"
  input Real q[4] "Unit quaternion";
  input Real step "Central-difference step";
  output Real J[3, 3];
protected
  Real basis[3, 3];
  Real forward[3];
  Real backward[3];
algorithm
  basis := identity(3);
  for j in 1:3 loop
    forward := Robotics.LieGroups.SO3.Quat.log_map(Robotics.LieGroups.SO3.Quat.product(
      q, Robotics.LieGroups.SO3.Quat.inverse(Robotics.LieGroups.SO3.Quat.product(
        q, Robotics.LieGroups.SO3.Quat.exp_map(step * basis[:, j])))));
    backward := Robotics.LieGroups.SO3.Quat.log_map(Robotics.LieGroups.SO3.Quat.product(
      q, Robotics.LieGroups.SO3.Quat.inverse(Robotics.LieGroups.SO3.Quat.product(
        q, Robotics.LieGroups.SO3.Quat.exp_map(-step * basis[:, j])))));
    J[:, j] := (forward - backward) / (2.0 * step);
  end for;
end fdSo3InverseJacobian;
