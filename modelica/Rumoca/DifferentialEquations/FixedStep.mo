// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package FixedStep "Fixed time grids and first-order updates"
  import T = Rumoca.LinearAlgebra.Transformations;

  function defaults "Step without a caller hint, explicit order and lifetime of a velocity Jacobian"
    output Real step;
    output Integer order;
    output Integer reuse;
  algorithm
    step := 1.0e-3;
    order := 4;
    reuse := 200;
  end defaults;

  function roundoff "Shared Model Exchange resolution for an accepted interval"
    input Real timePoint;
    input Real duration;
    output Real resolution;
  algorithm
    resolution := intervalRoundoff(timePoint,duration,100);
  end roundoff;

  function intervalRoundoff "Resolution of a time interval in the plan's rounding units"
    input Real t;
    input Real duration;
    input Real units;
    output Real margin;
  algorithm
    margin := max(units*2.220446049250313e-16*(abs(t)+abs(duration)),2.2250738585072014e-308);
  end intervalRoundoff;

  function bounds "Closed sampling interval including the time resolution"
    input Real first;
    input Real last;
    output Real limits[2];
  protected
    Real margin;
  algorithm
    margin := roundoff(first,last-first);
    limits := {first-margin,last+margin};
  end bounds;

  function gridCount "Nearest number of whole intervals from zero, rounding a half step up"
    input Real stopTime;
    input Real step;
    output Real count;
  protected
    Real intervals = stopTime/step;
    Real whole = floor(intervals);
  algorithm
    // Round the fractional part on its own. Adding a half before floor
    // could round a representable value just below the tie up to the tie.
    count := whole+floor(2*(intervals-whole));
  end gridCount;

  function gridTime "Coordinate on a uniform grid, independent of intervening events"
    input Real index;
    input Real step;
    output Real t;
  algorithm
    t := index*step;
  end gridTime;

  function heunPredictor "Evaluate the first explicit stage of a two-stage rule"
    input Real x;
    input Real h;
    input Real weight;
    input Real rate;
    output Real point;
  algorithm
    point := x+h*(weight*rate);
    annotation(Documentation(info="<html>
<p>Multiply the initial derivative by the step duration and stage weight, then add it to
the original state. With weight 1 the result is the forward Euler prediction. Evaluate
the second derivative sample at that predicted state.</p>
</html>"));
  end heunPredictor;

  function heunCorrector "Blend the rates from a two-stage explicit step"
    input Real x;
    input Real h;
    input Real firstWeight;
    input Real firstRate;
    input Real lastWeight;
    input Real lastRate;
    output Real point;
  algorithm
    point := x+h*(firstWeight*firstRate+lastWeight*lastRate);
    annotation(Documentation(info="<html>
<p>Pass the original state and step duration, then each weight followed by its derivative
sample. For the explicit trapezoidal rule use equal weights of 0.5 with the initial
rate and the rate at the Euler prediction.</p>
</html>"));
  end heunCorrector;

  function duration "Remaining time to a scheduled boundary"
    input Real startTime;
    input Real endTime;
    output Real h;
  algorithm
    h := endTime-startTime;
  end duration;

  function interval "Clip to the host bound and land exactly on the last coordinate"
    input Real startTime(unit="s");
    input Real latest(unit="s");
    input Real step(unit="s");
    input Real maximum(unit="s") = step;
    output Real bounds[2] "Duration and end coordinate";
  protected
    Real remaining = duration(startTime,latest);
    Real h = min(step, maximum);
  algorithm
    bounds := if remaining <= h then {remaining, latest} else {h, startTime + h};
  end interval;

  function fraction "Position of an observation in the accepted interval"
    input Real startTime(unit="s");
    input Real endTime(unit="s");
    input Real t(unit="s");
    output Real theta;
  algorithm
    theta := if endTime > startTime then
      min(1.0, max(0.0, (t - startTime)/(endTime - startTime))) else 1.0;
  end fraction;

  function stageTime "Use the exact boundary coordinates for the first and last stages"
    input Real t;
    input Real h;
    input Real last;
    input Real abscissa;
    output Real atTime;
  algorithm
    atTime := if abscissa == 0 then t else if abscissa == 1 then last else t+abscissa*h;
  end stageTime;

  function chord "Weighted endpoint form of a linear continuous extension"
    input Real first;
    input Real last;
    input Real theta;
    output Real value;
  algorithm
    value := (1-theta)*first+theta*last;
  end chord;

  function hermite "Cubic extension with the step used to evaluate the stage rates"
    input Real first;
    input Real last;
    input Real startRate;
    input Real endRate;
    input Real h;
    input Real theta;
    output Real value;
  protected
    Real curvature = (1-2*theta)*(last-first)+(theta-1)*h*startRate+theta*h*endRate;
  algorithm
    value := chord(first,last,theta)+theta*(theta-1)*curvature;
  end hermite;

  function linear "First-order continuous extension with exact endpoints"
    input Real first;
    input Real last;
    input Real theta;
    output Real value;
  algorithm
    value := if theta <= 0.0 then first else if theta >= 1.0 then last
             else first + theta*(last - first);
  end linear;

  function cartesian "Semi-implicit Euler for one position and velocity pair"
    input Real position;
    input Real velocity;
    input Real acceleration;
    input Real h(unit="s");
    output Real next[2];
  protected
    Real v = T.accumulate(velocity, h, acceleration);
  algorithm
    next := {T.accumulate(position, h, v), v};
  end cartesian;

  function rightHandSide "Scale one derivative for the linearly implicit system"
    input Real rate;
    input Real h(unit="s");
    output Real rhs;
  algorithm
    rhs := T.scaleEntry(h, rate);
  end rightHandSide;

  function endpoint "Apply the solved increment to the accepted state"
    input Real x;
    input Real increment;
    output Real value;
  algorithm
    value := x + increment;
  end endpoint;

  function linearlyImplicit "One Euler step with a supplied state Jacobian"
    input Real x[:];
    input Real rate[size(x,1)];
    input Real jacobian[size(x,1),size(x,1)];
    input Real h(unit="s");
    output Real next[size(x,1)];
    output Boolean solved;
  protected
    Real matrix[size(x,1),size(x,1)];
    Real rhs[size(x,1),1];
    Real delta[size(x,1),1];
    Integer pivots[size(x,1)];
  algorithm
    next := x;
    for i in 1:size(x,1) loop
      rhs[i,1] := rightHandSide(rate[i], h);
      for j in 1:size(x,1) loop
        matrix[i,j] := Rumoca.LinearAlgebra.Sparse.LU.shiftedEntry(i == j, h, jacobian[i,j]);
      end for;
    end for;
    (matrix, pivots, solved) := Rumoca.LinearAlgebra.factorDense(matrix, 0.0);
    if solved then
      delta := Rumoca.LinearAlgebra.solveFactoredDense(matrix, pivots, rhs);
      for i in 1:size(x,1) loop
        next[i] := endpoint(x[i], delta[i,1]);
      end for;
    end if;
  end linearlyImplicit;
  annotation(Documentation(info="<html>
<p>For a scalar Heun step on <code>dx/dt = -x</code> with time in seconds and decay rate
1/s, start at 1 and take a 0.1 s step.
<a href=\"modelica://Rumoca.DifferentialEquations.FixedStep.heunPredictor\">heunPredictor</a>
with weight 1 gives 0.9. Evaluate the rate there, then use
<a href=\"modelica://Rumoca.DifferentialEquations.FixedStep.heunCorrector\">heunCorrector</a>
with weights 0.5 and rates -1 and -0.9. The result is 0.905, close to
<code>exp(-0.1)</code>.</p>
<p>The caller evaluates the derivatives. Keep the original state for the correction and
use the same step duration in both stages.</p>
</html>"));
end FixedStep;
