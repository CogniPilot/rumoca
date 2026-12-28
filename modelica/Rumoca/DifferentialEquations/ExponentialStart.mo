// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package ExponentialStart "Resolve rapidly decaying transients before building a BDF history"
  import B = Rumoca.DifferentialEquations.BackwardDifferences;

  function decayMargin "Projected loss of speed over the available time"
    input Real initialRate;
    input Real probeRate;
    input Real atol;
    input Real probeStep;
    input Real horizon;
    output Real margin;
  protected
    Real speed = initialRate/atol;
    Real loss = (initialRate-probeRate)/atol;
  algorithm
    // Sum in nominal coordinates. For y' = -lambda*y the sum is
    // positive precisely when the horizon exceeds one decay time.
    margin := speed*(horizon*loss-probeStep*speed);
  end decayMargin;

  function rowNorm "One term of the infinity norm in nominal coordinates"
    input Real rowSum;
    input Real entry;
    input Real columnScale;
    input Real rowScale;
    output Real next;
  algorithm
    next := rowSum + abs(entry)*(columnScale/rowScale);
  end rowNorm;

  function spacing "Limit the distance over which to use the power series"
    input Real norm;
    input Real limit;
    output Real h;
  algorithm
    h := if norm > 0 then min(limit,6/norm) else 0;
  end spacing;

  function tangent "Rate at the probe predicted from the initial rate"
    input Real rate;
    input Real entry;
    input Real probe;
    input Real base;
    output Real next;
  algorithm
    next := rate + entry*(probe-base);
  end tangent;

  function probeError "Weighted displacement unexplained by the state Jacobian"
    input Real h;
    input Real rate;
    input Real prediction;
    input Real value;
    input Real atol;
    input Real rtol;
    output Real error;
  algorithm
    error := abs(B.scaledError(h*(rate-prediction),value,atol,rtol));
  end probeError;

  function accumulate "One sparse matrix product or Horner term"
    input Real sumSoFar;
    input Real factor;
    input Real value;
    output Real next;
  algorithm
    next := sumSoFar + factor*value;
  end accumulate;

  function coefficient "Integrate one power of the rate polynomial"
    input Real rate;
    input Real h;
    input Real degree;
    output Real term;
  algorithm
    term := rate*(h/degree);
  end coefficient;

  function horner "Accumulate value and derivative in step coordinates"
    input Real higher[2];
    input Real term;
    input Real theta;
    input Real degree;
    output Real pair[2];
  algorithm
    pair := {term+theta*higher[1],degree*term+theta*higher[2]};
  end horner;

  function tailWeight "Geometric bound as a multiple of the last term, negative if unbounded"
    input Real h;
    input Real norm;
    input Real degree;
    output Real weight;
  algorithm
    weight := if h*norm < degree+1 then h*norm/(degree+1-h*norm) else -1;
  end tailWeight;

  function tailBound "Omitted linear series in absolute error units"
    input Real last;
    input Real atol;
    input Real weight;
    output Real error;
  algorithm
    error := abs(last/atol)*weight;
  end tailBound;

  function endpoint "ODE defect, initial and final speeds and scaled step increment"
    input Real h;
    input Real derivative;
    input Real initialRate;
    input Real rate;
    input Real value;
    input Real atol;
    input Real rtol;
    output Real measures[4];
  algorithm
    measures := {abs(B.scaledError(derivative-h*rate,value,atol,rtol)),
                 abs(initialRate/atol),abs(rate/atol),abs(B.scaledError(h*rate,value,atol,rtol))};
  end endpoint;

  function handoff "A positive BDF spacing, zero to continue startup, or a negative refusal"
    input Real h;
    input Real initialSpeed;
    input Real finalSpeed;
    input Real increment;
    input Real budget;
    input Real limit;
    output Real next;
  algorithm
    // Once the motion is within the correction budget, limit the first
    // linear prediction to one error weight at the measured endpoint rate.
    // Require geometric decay. A stiff but dormant mode must not hold the
    // whole system at its short time scale while a slow mode evolves.
    next := if finalSpeed > initialSpeed/2 or initialSpeed <= 0 then -1 else
      if increment > budget then 0 else
      if increment > 0 then min(limit,h/increment) else limit;
  end handoff;

  annotation (Documentation(info="<html>
<p>For a frozen state Jacobian J, expand the solution of the locally affine
equation about the accepted state. In step coordinates its first coefficient
is h f and higher coefficients satisfy a[k+1] = h J a[k] / (k+1).
The tail after degree k is bounded by a geometric series with ratio
h ||J|| / (k+1). This bound applies to the affine equation only.</p>
<p>Compare the prediction with the model at the forward Euler probe, then
check the polynomial derivative against actual model evaluations at the
midpoint and endpoint. The sampled defects measure departures from the
linearization. Return to ordinary BDF when the rate stops decaying or a
trial fails its checks.</p>
</html>"));
end ExponentialStart;
