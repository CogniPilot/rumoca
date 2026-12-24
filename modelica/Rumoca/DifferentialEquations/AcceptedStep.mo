// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
partial function AcceptedStep "One accepted numerical step and its continuous extension"
  input RightHandSide f "Derivative function supplied by the caller";
  input Real t(unit="s") "Time at the last accepted state";
  input Real x[:] "Last accepted state";
  input Real h(unit="s") "Positive trial duration bounded by the next hard stop";
  input Real atol[size(x,1)] "Absolute tolerances in the respective state units";
  input Real rtol "Relative tolerance";
  input Integer maxTrials(min=1) = 32 "Maximum attempts for an adaptive step";
  input Real startDerivative[size(x,1)] = zeros(size(x,1)) "Optional derivative at the accepted start";
  input Boolean reuseStartDerivative = false "The supplied derivative was evaluated at this unchanged initial point";
  output Real xNext[size(x, 1)] "Candidate endpoint, or x when the step fails";
  output Real acceptedStep(unit="s") "Zero when no trial was accepted";
  output Real suggestedStep(unit="s") "Suggested duration of the next trial";
  output Real dense[size(x,1),4] "Coefficients for interpolateStep";
  output Real endDerivative[size(x,1)] "Derivative of the accepted endpoint when available";
  output Boolean endDerivativeAvailable "The solver evaluated the derivative at t + acceptedStep and xNext";
  annotation (Documentation(info="<html>
<p>Pass a nonempty state and a positive trial duration that advances time.
For an adaptive method, supply positive per-state absolute tolerances and
a nonnegative relative tolerance. The host sets the next event boundary by
clipping the trial duration.</p>
<p>A zero <code>acceptedStep</code> signals failure. On success,
<code>xNext</code> is at <code>t + acceptedStep</code>. The suggested size
for the next step can exceed the current bound. Interpret <code>dense</code>
using <a href='modelica://Rumoca.DifferentialEquations.interpolateStep'>interpolateStep</a>
only for an accepted step. Use <code>endDerivative</code> only when
<code>endDerivativeAvailable</code> is true.</p>
</html>"));
end AcceptedStep;
