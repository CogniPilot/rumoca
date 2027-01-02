// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package Continuation "Adaptive continuation from a simplified system to the actual equations"
  function limits "Initial spacing, resolution and total trial budget"
    output Real first;
    output Real minimum;
    output Integer attempts;
  algorithm
    first := 0.125;
    minimum := 1/16384;
    attempts := 256;
  end limits;

  function propose "Land on the actual equations without overshooting"
    input Real accepted;
    input Real step;
    output Real candidate;
  algorithm
    candidate := min(1,accepted+step);
  end propose;

  function advance "Grow a successful step while respecting a previously rejected endpoint"
    input Real accepted;
    input Real step;
    input Boolean endpointRejected;
    input Real minimum;
    output Real nextStep;
  protected
    Real remaining = 1-accepted;
    Real base;
    Real limit;
  algorithm
    // After an endpoint refusal grow from at most half of the remaining
    // interval and reserve a full final step whenever two still fit.
    if endpointRejected and remaining >= 2*minimum then
      base := min(step,0.5*remaining);
      limit := remaining-minimum;
    else
      base := step;
      limit := remaining;
    end if;
    nextStep := min(limit,max(minimum,1.5*base));
  end advance;

  function retry "Bisect a failed increment until the resolution is reached"
    input Real step;
    input Real minimum;
    output Real reduced;
    output Boolean exhausted;
  algorithm
    reduced := 0.5*step;
    exhausted := reduced < minimum;
  end retry;

  function interiorStart "Bisect between an undefined start and a finite stalled projection"
    input Real lower "Last point outside the residual domain";
    input Real upper "First point with a finite residual that failed to converge";
    input Real minimum;
    output Real candidate;
    output Boolean exhausted;
  protected
    Real step;
  algorithm
    (step,exhausted) := retry(upper-lower,minimum);
    candidate := propose(lower,step);
  end interiorStart;
  annotation(Documentation(info="<html>
<p>The continuation parameter runs from the simplified problem at zero to the actual
equations at one.
<a href=\"modelica://Rumoca.DifferentialEquations.Continuation.propose\">propose</a>
caps the next parameter at one. A failed trial can be retried at a smaller increment.
The default initial spacing is 0.125.</p>
</html>"));
end Continuation;
