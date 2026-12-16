// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
partial function RightHandSide "Derivative of the state at a trial point"
  input Real t(unit="s") "Trial time";
  input Real x[:] "Trial state";
  output Real dx[size(x, 1)] "Time derivatives in state order";
end RightHandSide;
