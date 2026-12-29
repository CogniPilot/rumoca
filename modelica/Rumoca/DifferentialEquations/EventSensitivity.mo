// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package EventSensitivity "Locate a scalar guard crossing and transport sensitivities at a fixed clock"
  function guardHorizon "Time until a positive guard could first reach its safety margin"
    input Real h(unit="s") "Duration covered by the bounds";
    input Real gap "Lower bound on the guard at the start";
    input Real closingSpeed "Nonnegative upper bound on initial approach speed";
    input Real accelerationBound "Nonnegative bound on approach acceleration over the interval";
    input Real margin "Reserved uncertainty in guard units";
    output Real duration(unit="s") "Recheck the guard at or before this time";
  protected
    Real clearance;
  algorithm
    assert(h > 0 and closingSpeed >= 0 and accelerationBound >= 0 and margin >= 0,
      "Guard horizon requires positive duration and nonnegative bounds");
    clearance := gap - margin;
    if clearance <= 0 then
      duration := 0;
    elseif h*(closingSpeed + 0.5*h*accelerationBound) < clearance then
      duration := h;
    else
      duration := min(h,2*clearance/(closingSpeed + sqrt(closingSpeed^2 + 2*accelerationBound*clearance)));
    end if;
    annotation(Documentation(info="<html>
<p>Assumes the guard is bounded below by <code>gap - closingSpeed*t -
accelerationBound*t^2/2</code> throughout the interval. This bounds only the
time before the next guard query. Independently respect integration error,
scheduled stops and other guards. Recompute after any mode change. Without
a proven bound, check the guard on the trial step.</p></html>"));
  end guardHorizon;

  function clearInterval "Can the Hermite cubic be excluded from the guard tolerance band?"
    input Real h(unit="s") "Interval covered by the incoming motion";
    input Real startValue, endValue, startRate, endRate;
    input Real valueTolerance "Absolute uncertainty in guard units";
    input Real unitRoundoff "Upper bound for relative arithmetic error, e.g. 2^(-24) for binary32";
    output Boolean clear "True only when the cubic stays strictly on one side";
  protected
    Real first, last, scale, padding, bound;
  algorithm
    first := h*startRate/3;
    last := h*endRate/3;
    scale := max(max(abs(startValue),abs(endValue)),max(abs(first),abs(last)));
    // An absolute allowance based on the operands survives cancellation
    // between the endpoint and its tangent contribution.
    padding := 16*unitRoundoff*scale;
    bound := valueTolerance + padding;
    clear := h > 0 and valueTolerance >= 0 and unitRoundoff > 0 and
      padding > 0 and bound > valueTolerance and
      ((startValue > bound and endValue > bound and
        startValue+first > bound and endValue-last > bound) or
       (startValue < -bound and endValue < -bound and
        startValue+first < -bound and endValue-last < -bound));
    annotation(Documentation(info="<html>
<p>The cubic is a convex combination of its four Bernstein control values.
Each must clear the tolerance, including both endpoints. A zero at the start
therefore still requires a full query. A false result is inconclusive.</p>
<p>Use finite samples and a unit roundoff appropriate for the executing
precision. The padding covers roundoff in forming the control values with
ordinary, correctly rounded arithmetic in the normal range. Include sensor,
integration and interpolation uncertainty separately in the tolerance.
This test bounds the interpolant alone, not the physical motion.</p></html>"));
  end clearInterval;

  function firstCrossing "Earliest zero of cubic Hermite guard interpolants on a trial step"
    input Real h(unit="s") "Step duration in the incoming mode";
    input Real values[:,2] "One row per guard, start and end values";
    input Real rates[size(values,1),2] "Total time derivatives in guard units per second";
    input Real timeTolerance(unit="s") "Root resolution and simultaneous-event tolerance";
    input Real valueTolerance "Uncertainty near stationary zeros in common guard units";
    input Real rateTolerance "Minimum magnitude of a transverse slope";
    output Real elapsed(unit="s") "Offset from the start, h when absent";
    output Integer surface "Guard row, or zero if no candidate";
    output Real rate "Incoming guard derivative at the candidate";
    output Boolean regular "Isolated transverse crossing, suitable for a time derivative";
  protected
    Real offset, slope;
    Boolean found, transverse, tied;
  algorithm
    assert(h > 0 and timeTolerance > 0 and valueTolerance >= 0 and rateTolerance >= 0,
      "Positive event interval and resolution, nonnegative guard tolerances required");
    elapsed := h;
    surface := 0;
    rate := 0;
    regular := false;
    for i in 1:size(values,1) loop
      (offset,slope,found,transverse) := locate(h,values[i,:],rates[i,:],
        timeTolerance,valueTolerance,rateTolerance);
      if found then
        tied := surface > 0 and abs(offset - elapsed) <= timeTolerance;
        if surface == 0 or offset < elapsed then
          elapsed := offset;
          surface := i;
          rate := slope;
          regular := transverse;
        end if;
        if tied then
          regular := false;
        end if;
      end if;
    end for;
    annotation(Documentation(info="<html>
<p>All rows must use comparable scales. Start in the current mode and
supply the continuation of that mode over the full step. An isolated zero
exactly at the start belongs to the previous step. A stationary start,
a near-zero extremum, a shallow slope or simultaneous guards require
separate treatment. A zero at the end defines an outgoing trace only.</p>
<p>Stationary points partition each cubic into monotone intervals, so
entry and exit can be found even with matching endpoint signs. After the
first crossing apply the event and recompute the remainder. The cubic
only describes the supplied samples. Refine the physical trajectory
when its interpolation error is uncertain.</p></html>"));
  end firstCrossing;

  function forward "Apply the event-time correction to one reset tangent"
    input Real resetTangent[:] "R_x dx + R_p dp at fixed time";
    input Real guardTangent "g_x dx + g_p dp at fixed time";
    input Real flowJump[size(resetTangent,1)] "fPlus - R_x fMinus - R_t";
    input Real rate "g_x fMinus + g_t";
    input Boolean regular "Isolated and transverse";
    output Real tangent[size(resetTangent,1)] "Outgoing fixed-time tangent";
    output Real timeTangent "Derivative of absolute event time";
  algorithm
    assert(regular and abs(rate) > 0,"Event time requires one transverse crossing");
    timeTangent := -guardTangent/rate;
    tangent := resetTangent - flowJump*timeTangent;
  end forward;

  function guardAdjoint "Seed for the guard pullback in addition to the reset pullback"
    input Real seed[:] "Outgoing state adjoint";
    input Real flowJump[size(seed,1)] "fPlus - R_x fMinus - R_t";
    input Real rate "g_x fMinus + g_t";
    input Boolean regular "Isolated and transverse";
    input Real timeSeed=0 "Direct objective derivative with respect to the event time";
    output Real guardSeed "Multiply by the guard gradient in state and parameters";
  algorithm
    assert(regular and abs(rate) > 0,"Event time requires one transverse crossing");
    guardSeed := (seed*flowJump - timeSeed)/rate;
  end guardAdjoint;

protected
  function cuts "Partition at both possible stationary points of the Hermite cubic"
    input Real secant, first, last;
    output Real theta[4];
  protected
    Real a, b, c, scale, discriminant, q, left, right;
  algorithm
    // The physical rate at fraction u is a*u^2 + b*u + c.
    scale := max(abs(secant),max(abs(first),abs(last)));
    a := if scale > 0 then 3*(first/scale + last/scale - 2*(secant/scale)) else 0;
    b := if scale > 0 then last/scale - first/scale - a else 0;
    c := if scale > 0 then first/scale else 0;
    discriminant := b*b - 4*a*c;
    left := 1;
    right := 1;
    if a == 0 and b <> 0 then
      left := -c/b;
    elseif a <> 0 and discriminant >= 0 then
      // Recover the second root from the product to avoid cancellation.
      q := -0.5*(b + (if b < 0 then -sqrt(discriminant) else sqrt(discriminant)));
      left := q/a;
      right := if q <> 0 then c/q else left;
    end if;
    theta := {0,min(1,max(0,min(left,right))),min(1,max(0,max(left,right))),1};
  end cuts;

  function refine "Safeguarded Newton search on one monotone interval"
    input Real h, values[2], rates[2], left, right, startValue, endValue, tolerance;
    output Real offset, slope;
  protected
    Real lo, hi, theta, value, trial, rateChange, secant, curvature;
  algorithm
    lo := left;
    hi := right;
    theta := lo + (hi-lo)*(startValue/(startValue-endValue));
    offset := h*theta;
    slope := rates[1];
    secant := (values[2]-values[1])/h;
    curvature := 2*secant-rates[1]-rates[2];
    // Bound the change in the quadratic rate across one tolerance.
    rateChange := (abs(rates[2]-rates[1]) + 3*abs(curvature))*(tolerance/h);
    for k in 1:72 loop
      value := DenseOutput.evaluate(values[1],h,theta,secant,rates[1]-secant,curvature,0);
      slope := rates[1] + theta*(rates[2]-rates[1] + 3*(1-theta)*curvature);
      offset := h*theta;
      // If the rate stays above half its current magnitude for one
      // tolerance, the next sign change must lie within that distance.
      if value == 0 or (hi-lo)*h <= tolerance or
          (abs(slope) > 2*rateChange and 2*abs(value) <= abs(slope)*tolerance) then
        return;
      end if;
      if (value < 0) == (startValue < 0) then
        lo := theta;
      else
        hi := theta;
      end if;
      trial := if k <= 8 and slope <> 0 then theta - (value/slope)/h else lo;
      theta := if trial > lo and trial < hi then trial else lo + (hi-lo)/2;
    end for;
    assert(false,"Guard time tolerance below bisection resolution");
  end refine;

  function locate "Find the first root or unresolved extremum of one guard"
    input Real h, values[2], rates[2], timeTolerance, valueTolerance, rateTolerance;
    output Real offset, slope;
    output Boolean found, transverse;
  protected
    Real theta[4], left, right, secant;
  algorithm
    offset := 0;
    slope := rates[1];
    found := abs(values[1]) <= valueTolerance and abs(rates[1]) <= rateTolerance;
    transverse := false;
    if found then
      return;
    end if;
    secant := (values[2]-values[1])/h;
    theta := cuts(secant,rates[1],rates[2]);
    left := values[1];
    for j in 2:4 loop
      if theta[j] > theta[j-1] then
        right := if theta[j] == 1 then values[2] else
          DenseOutput.evaluate(values[1],h,theta[j],secant,rates[1]-secant,2*secant-rates[1]-rates[2],0);
        if abs(right) <= valueTolerance then
          found := true;
          offset := theta[j]*h;
          slope := if theta[j] == 1 then rates[2] else 0;
          transverse := theta[j] == 1 and right == 0 and abs(slope) > rateTolerance;
          return;
        elseif left <> 0 and (left < 0) <> (right < 0) then
          (offset,slope) := refine(h,values,rates,theta[j-1],theta[j],left,right,timeTolerance);
          found := true;
          transverse := abs(slope) > rateTolerance;
          return;
        end if;
        left := right;
      end if;
    end for;
  end locate;

  annotation(Documentation(info="<html>
<p>The host determines the incoming state, active guard, reset R and vector
fields fMinus and fPlus. Supply their directional derivatives in the same
state order. If the vector field is continuous with an identity reset the
flow jump vanishes. A loss on the event time can still have a derivative.</p>
<p>For the reverse sweep add the guard pullback returned by
<a href='modelica://Rumoca.DifferentialEquations.EventSensitivity.guardAdjoint'>guardAdjoint</a>
to the ordinary reset pullback. Both include any direct parameter terms.
See <a href='https://arxiv.org/abs/2306.06862'>Kong et al., Saltation
Matrices</a>.</p></html>"));
end EventSensitivity;
