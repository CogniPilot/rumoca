within Rumoca.DifferentialEquations;
function rk4MeanSlope "Classical RK4 endpoint weights"
  input Real slopes[4, :];
  output Real meanSlope[size(slopes, 2)];
algorithm
  meanSlope := (slopes[1, :] + 2*slopes[2, :] + 2*slopes[3, :] + slopes[4, :])/6;
end rk4MeanSlope;
