within Rumoca.Tests.Assertions;
function boxQPWarmStartIterations "Sweeps boxQP needs when warm-started at x0 with explicit settings"
  input Real H[:, size(H, 1)];
  input Real g[size(H, 1)];
  input Real lower[size(H, 1)];
  input Real upper[size(H, 1)];
  input Real x0[size(H, 1)];
  output Real sweeps "Iterations as a Real; a negative value means the solve did not converge";
protected
  Real x[size(H, 1)];
  Integer active[size(H, 1)];
  Real residual;
  Integer iterations;
  Boolean converged;
algorithm
  (x, active, residual, iterations, converged) := Optimization.boxQP(
    H, g, lower, upper, x0,
    Optimization.SolverSettings(maxIterations = 1000, tolerance = 1.0e-12));
  sweeps := if converged then iterations else -1.0;
  annotation(Documentation(info="<html>
<p>Start from x0 and compare sweep counts for different initial guesses using the same bounds.
The test fixes tolerance at 1e−12 and the iteration limit at 1000. A result of −1 marks
nonconvergence.</p>
</html>"));
end boxQPWarmStartIterations;
