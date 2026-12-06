// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function bogackiShampineStep "Advance by one accepted Bogacki-Shampine 3(2) step"
  extends AcceptedStep;
algorithm
  (xNext,acceptedStep,suggestedStep,dense) := adaptiveEmbeddedStep(
    f,t,x,h,atol,rtol,maxTrials,function bogackiShampineTrial(),3);
  annotation(Inline=true);
end bogackiShampineStep;
