within Robotics.Tests.RuleChecks;
function fdSe23InverseJacobian
  "Central difference of SE_2(3) inverse, right-trivialized on both sides"
  input Real X[10] "Element";
  input Real step "Central-difference step";
  output Real J[9, 9];
protected
  Real basis[9, 9];
  Real forward[9];
  Real backward[9];
algorithm
  basis := identity(9);
  for j in 1:9 loop
    forward := Robotics.LieGroups.SE23.Quat.log_map(Robotics.LieGroups.SE23.Quat.product(
      X, Robotics.LieGroups.SE23.Quat.inverse(Robotics.LieGroups.SE23.Quat.product(
        X, Robotics.LieGroups.SE23.Quat.exp_map(step * basis[:, j])))));
    backward := Robotics.LieGroups.SE23.Quat.log_map(Robotics.LieGroups.SE23.Quat.product(
      X, Robotics.LieGroups.SE23.Quat.inverse(Robotics.LieGroups.SE23.Quat.product(
        X, Robotics.LieGroups.SE23.Quat.exp_map(-step * basis[:, j])))));
    J[:, j] := (forward - backward) / (2.0 * step);
  end for;
end fdSe23InverseJacobian;
