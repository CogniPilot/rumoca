// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
partial function AcceptedStep "One accepted numerical step and its continuous extension"
  input RightHandSide f;
  input Real t(unit="s");
  input Real x[:];
  input Real h(unit="s") "Positive trial duration bounded by the next hard stop";
  input Real atol[size(x,1)] "Absolute tolerances in the respective state units";
  input Real rtol "Relative tolerance";
  input Integer maxTrials(min=1)=32;
  output Real xNext[size(x,1)];
  output Real acceptedStep(unit="s") "Zero when no trial was accepted";
  output Real suggestedStep(unit="s");
  output Real dense[size(x,1),4] "Coefficients for interpolateStep";
end AcceptedStep;
