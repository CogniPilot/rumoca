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

  annotation (Documentation(info="<html>
<p>The initial test leaves headroom for step growth. The nominal-scaled
Jacobian infinity norm bounds the spectral radius at the initial point.
It need not describe the system later in the integration.</p>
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
