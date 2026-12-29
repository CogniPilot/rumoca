// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function embeddedStepFactor "Bound the trial step ratio for a local error of known order"
  import M = Rumoca.DifferentialEquations.EmbeddedMethods;
  input Real errorNorm(min=0);
  input Integer errorOrder(min=1);
  output Real factor;
algorithm
  factor := M.stepFactor(errorNorm,-1.0/errorOrder,M.safety,M.minimumFactor,M.maximumFactor);
  annotation(Inline=true);
end embeddedStepFactor;
