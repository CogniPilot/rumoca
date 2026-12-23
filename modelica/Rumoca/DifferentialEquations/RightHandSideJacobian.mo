// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
partial function RightHandSideJacobian "State Jacobian of a derivative function"
  input Real t(unit="s");
  input Real x[:];
  output Real jacobian[size(x,1),size(x,1)];
end RightHandSideJacobian;
