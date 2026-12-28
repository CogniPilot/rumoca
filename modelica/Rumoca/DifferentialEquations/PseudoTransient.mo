// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package PseudoTransient "Continuation to a steady state of der(x) = f(x)"
  function rates "Accumulate the smallest and largest nonzero diagonal rates"
    input Real previous[2] "Start with {0,0}";
    input Real diagonal "Partial derivative of f[i] with respect to x[i]";
    output Real bounds[2];
  protected
    Real rate = abs(diagonal);
  algorithm
    bounds := {if previous[1] <= 0 then rate else if rate <= 0 then previous[1]
               else min(previous[1],rate), max(previous[2],rate)};
  end rates;

  function inverseStep "Double the pseudo-time step, reserving half the iterations for Newton"
    input Real bounds[2] "Diagonal rate range at the initial iterate";
    input Real iteration "Zero-based iteration";
    input Real budget;
    output Real shift;
  algorithm
    // The geometric mean gives the initial inverse time scale in 1/s.
    // A change of time unit scales the entire sequence by the same factor.
    shift := if 2*iteration < budget then
        sqrt(bounds[1])*sqrt(bounds[2])*0.5^iteration else 0;
  end inverseStep;

  function shiftedDiagonal "Jacobian entry in the row of der(x[i]) and column of x[i]"
    input Real diagonal;
    input Real shift;
    output Real value;
  algorithm
    value := diagonal - shift;
  end shiftedDiagonal;

  annotation(Documentation(info="<html>
<p>One linearized backward Euler step toward a steady state solves
<code>(J - I/h) delta = -f(x)</code> with physical time held fixed.
The shift decreases to zero and the final iterations use ordinary Newton.
Only the original steady equations determine convergence.</p>
<p>See C. T. Kelley and D. E. Keyes,
<a href=\"https://doi.org/10.1137/S0036142996304796\">Convergence Analysis
of Pseudo-Transient Continuation</a>. This implementation uses a geometric
step sequence based on the initial Jacobian.</p>
</html>"));
end PseudoTransient;
