within Rumoca.DifferentialEquations;
function rk4Dense "Cubic continuous extension of classical RK4 from its four stage derivatives"
  input Real slopes[4, :];
  output Real dense[size(slopes, 2), 4];
protected
  Real meanSlope[size(slopes, 2)];
algorithm
  meanSlope := rk4MeanSlope(slopes);
  for i in 1:size(slopes, 2) loop
    dense[i, 1] := meanSlope[i];
    dense[i, 2] := slopes[1, i] - meanSlope[i];
    dense[i, 3] := meanSlope[i] - slopes[4, i] - dense[i, 2];
    dense[i, 4] := 0;
  end for;
end rk4Dense;
