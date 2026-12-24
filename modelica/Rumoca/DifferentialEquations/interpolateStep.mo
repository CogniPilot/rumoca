within Rumoca.DifferentialEquations;
function interpolateStep "Evaluate the accepted step at a fraction theta of its duration"
  input Real x[:] "Accepted start state";
  input Real h(unit="s") "Accepted step duration";
  input Real dense[size(x, 1), 4] "Continuous extension coefficients";
  input Real theta "Zero at the start and one at the end";
  output Real value[size(x, 1)];
algorithm
  assert(theta >= 0 and theta <= 1, "Interpolation requires a point within the step");
  for i in 1:size(x, 1) loop
    value[i] := x[i] + (h * theta) * (dense[i, 1] + (1 - theta) * (dense[i, 2]
        + theta * (dense[i, 3] + (1 - theta) * dense[i, 4])));
  end for;
  annotation (Documentation(info="<html>
<p>Pass the start state and duration of an accepted step together with the
coefficients returned by that step. The dimensionless fraction
<code>theta</code> ranges from zero at the initial state to one at the
endpoint. The interpolation order depends on the integration method.</p>
</html>"));
end interpolateStep;
