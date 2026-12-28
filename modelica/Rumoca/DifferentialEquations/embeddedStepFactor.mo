// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function embeddedStepFactor "Bound the trial step ratio for a local error of known order"
  input Real errorNorm(min=0);
  input Integer errorOrder(min=1);
  output Real factor;
algorithm
  factor := if errorNorm == 0 then 5
    else min(5,max(0.2,0.9 * errorNorm ^ (-1.0 / errorOrder)));
  annotation(Inline=true);
end embeddedStepFactor;
