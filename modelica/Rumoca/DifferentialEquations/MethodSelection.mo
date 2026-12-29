// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package MethodSelection "Estimate explicit step costs from available linearizations and stages"
  function initialMargin "Positive when the initial step has room to grow"
    input Real step;
    input Real jacobianNorm;
    output Real margin;
  algorithm
    margin := 0.5 - step*jacobianNorm;
  end initialMargin;

  function restartStep "Bound a controller suggestion using the new linearization"
    input Real initialStep;
    input Real jacobianNorm;
    input Real suggestion;
    output Real step;
  protected
    Real trial = min(2*initialStep, max(initialStep, suggestion));
    Boolean roomToGrow = initialMargin(trial, jacobianNorm) > 0;
  algorithm
    // At most one doubling, and only with the same headroom required
    // to start explicitly. The embedded error test still checks the trial.
    step := if roomToGrow then trial else initialStep;
  end restartStep;

  function endpointDistance "One term in a scaled difference of the two stages at c = 1"
    input Real a;
    input Real b;
    input Real scale;
    output Real square;
  protected
    Real difference = (a - b)/scale;
  algorithm
    square := difference*difference;
  end endpointDistance;

  function rateMargin "Negative for more than one estimated time constant per step"
    input Real step;
    input Real stateDistance2;
    input Real rateDistance2;
    output Real margin;
  algorithm
    margin := stateDistance2 - step*step*rateDistance2;
  end rateMargin;

  function fastRate "Estimate stiffness from the last two stages at the same time"
    import T = Rumoca.LinearAlgebra.Transformations;
    input Real step;
    input Real a[:];
    input Real b[size(a,1)];
    input Real da[size(a,1)];
    input Real db[size(a,1)];
    input Real scale[size(a,1)];
    output Boolean fast;
  protected
    Real state = 0.0;
    Real rate = 0.0;
    Real margin;
  algorithm
    for i in 1:size(a,1) loop
      state := state + endpointDistance(a[i],b[i],scale[i]);
      rate := rate + endpointDistance(da[i],db[i],scale[i]);
    end for;
    margin := rateMargin(step,state,rate);
    fast := not T.finite(margin) or margin < 0;
  end fastRate;

  function observe "Sample stiffness periodically and require persistent evidence before switching"
    input Integer remaining(min=0) "Steps to skip before the next estimate";
    input Integer consecutive(min=0);
    input Real step;
    input Real a[:];
    input Real b[size(a,1)];
    input Real da[size(a,1)];
    input Real db[size(a,1)];
    input Real scale[size(a,1)];
    output Integer skip;
    output Integer signals;
    output Boolean switchToImplicit;
  protected
    Integer interval = 8;
    Integer persistence = 3;
  algorithm
    if remaining > 0 then
      skip := remaining-1;
      signals := consecutive;
    elseif fastRate(step,a,b,da,db,scale) then
      skip := 0;
      signals := min(consecutive+1,persistence);
    else
      skip := interval-1;
      signals := 0;
    end if;
    switchToImplicit := signals >= persistence;
  end observe;

  annotation (Documentation(info="<html>
<p>The initial test leaves headroom for step growth. The nominal-scaled
Jacobian infinity norm bounds the spectral radius at the initial point.
It need not describe the system later in the integration. When restarting
at the end of an explicit interval the previous controller can suggest a
first spacing. The new Jacobian bounds that suggestion. The step starts
with a new slope and no previous stages.</p>
<p>The two Dormand-Prince stages at the end of a step evaluate the same
right-hand side at the same time but different states. For a scalar linear
equation, the ratio of the derivative difference to the state difference
recovers the magnitude of its rate exactly when the states differ. Compare
the length of the accepted step with the estimated time constant. A step
longer than that time can be stable yet expensive to repeat. Requiring this
signal on several steps limits reactions to isolated transients. Equal
stages provide no evidence.
These tests guide method selection only. The advancing method still owns
error estimation and step acceptance.</p>
</html>"));
end MethodSelection;
