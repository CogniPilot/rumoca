// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package DenseOutput "Continuous extension of accepted integration steps"
  function dormandPrinceSlope "Mean rate of the fifth-order Dormand-Prince step"
    import M = Rumoca.DifferentialEquations.EmbeddedMethods;
    input Real k1;
    input Real k3;
    input Real k4;
    input Real k5;
    input Real k6;
    output Real slope;
  algorithm
    slope := M.dpA[7,1]*k1 + M.dpA[7,3]*k3 + M.dpA[7,4]*k4
      + M.dpA[7,5]*k5 + M.dpA[7,6]*k6;
  end dormandPrinceSlope;

  function dormandPrinceStartDefect "Estimate an isolated first-stage contribution at a restart"
    input Real h;
    input Real k1;
    input Real k2;
    input Real k3;
    input Real k4;
    input Real k7;
    output Real defect;
  protected
    Real variation;
    Real excess;
  algorithm
    // The embedded pair sees only 71/57600 of a rate jump at the left
    // endpoint. Charge the full fifth-order weight for the part of the
    // first change (0 to 1/5) exceeding the variation on the rest of
    // the step (1/5, 3/10, 4/5, 1). For a smooth linear rate this is
    // zero. For a jump followed by a constant rate this is exact.
    variation := abs(k3-k2) + abs(k4-k3) + abs(k7-k4);
    excess := max(0,abs(k1-k2)-variation);
    defect := h*dormandPrinceSlope(excess,0,0,0,0);
  end dormandPrinceStartDefect;

  function shampine "Dormand-Prince quartic from the stages of a single step"
    input Real slope;
    input Real k1;
    input Real k3;
    input Real k4;
    input Real k5;
    input Real k6;
    input Real k7;
    output Real q[4];
  algorithm
    q[1] := slope;
    q[2] := k1 - slope;
    q[3] := slope - k7 - q[2];
    q[4] := -(12715105075.0 / 11282082432.0) * k1
          + (87487479700.0 / 32700410799.0) * k3 - (10690763975.0 / 1880347072.0) * k4
          + (701980252875.0 / 199316789632.0) * k5 - (1453857185.0 / 822651844.0) * k6
          + (69997945.0 / 29380423.0) * k7;
    annotation (Documentation(info="<html><p>Shampine (1986),
    <a href=\"https://doi.org/10.1090/S0025-5718-1986-0815836-3\">Some practical Runge-Kutta formulas</a>.</p></html>"));
  end shampine;

  function historyRatio "Use the adjacent step only on comparable grids"
    input Real previous;
    input Real current;
    output Real ratio "Previous step in current step units, or zero to use a single step";
  algorithm
    ratio := if previous > 0 and current > 0 and previous <= 2*current and current <= 2*previous
      then previous/current else 0;
  end historyRatio;

  function hermiteTail "Fit the previous value and rate while retaining both current endpoints"
    input Real r "Positive historyRatio";
    input Real previousSlope;
    input Real previousOffset "Previous initial rate minus previous slope";
    input Real slope;
    input Real offset "Initial rate minus slope";
    input Real curvature "Slope minus final rate minus offset";
    output Real tail[2] "Replace the fourth coefficient and supply the fifth";
  protected
    Real change = slope-previousSlope;
    Real product = r*(1+r);
    Real valueGap = change+(1+r)*(offset-r*curvature);
    Real rateGap = previousOffset-offset-change+r*(2*(curvature-offset)+3*r*curvature);
    Real atPrevious = valueGap/(product*(1+r));
  algorithm
    tail[2] := (rateGap+2*product*(1+2*r)*atPrevious)/(product*product);
    tail[1] := atPrevious+r*tail[2];
    annotation (Documentation(info="<html>
<p>In coordinates relative to the current start, divide displacements by the step length.
The cubic determined by the two endpoints and their rates can be extended by
<code>theta² (1-theta)² (a + b theta)</code> without changing any of those four data.
At <code>theta = -r</code> the previous displacement is <code>-r previousSlope</code>.
Matching it fixes <code>a - r b</code>. Matching the previous initial rate then fixes
<code>b</code>. Using the mean rates avoids subtracting nearly equal state values.</p>
<p>For a smooth trajectory this reproduces all polynomials of degree at most five.
Only use consecutive accepted steps of the same smooth segment. The ratio bound
keeps the earlier node away from the origin and limits the interval spanned by the fit.</p>
</html>"));
  end hermiteTail;

  function endpoint "Advance one coordinate with the mean rate"
    input Real start;
    input Real h;
    input Real slope;
    output Real value;
  algorithm
    value := start+h*slope;
  end endpoint;

  function fraction "Position in a step with the original integration duration"
    input Real t;
    input Real h;
    input Real sampleTime;
    output Real theta;
  algorithm
    theta := min(1.0,max(0.0,(sampleTime-t)/h));
  end fraction;

  function evaluate "Evaluate one coordinate in endpoint form"
    input Real start;
    input Real h;
    input Real theta;
    input Real slope;
    input Real offset;
    input Real curvature;
    input Real fourth;
    input Real fifth=0;
    output Real value;
  algorithm
    value := endpoint(start,h*theta,slope+(1-theta)*(offset+
      theta*(curvature+(1-theta)*(fourth+theta*fifth))));
  end evaluate;
  annotation(Documentation(info="<html>
<p>Interpolate observations inside a smooth accepted step using its original duration and
stage data.
<a href=\"modelica://Rumoca.DifferentialEquations.DenseOutput.shampine\">shampine</a>
constructs the Dormand–Prince quartic. Start a new interval after a discontinuity so
interpolation does not mix states across the jump.</p>
</html>"));
end DenseOutput;
