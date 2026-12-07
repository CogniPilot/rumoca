within Rumoca.DifferentialEquations;
partial function RightHandSide "Derivative of the state at a trial point"
  input Real t;
  input Real x[:];
  output Real dx[size(x, 1)];
end RightHandSide;
