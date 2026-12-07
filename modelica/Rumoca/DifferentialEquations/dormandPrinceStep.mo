within Rumoca.DifferentialEquations;
function dormandPrinceStep "Advance by one accepted Dormand-Prince 5(4) step"
  extends AcceptedStep;
algorithm
  (xNext,acceptedStep,suggestedStep,dense) := adaptiveEmbeddedStep(
    f,t,x,h,atol,rtol,maxTrials,function dormandPrinceTrial(),5);
  annotation(Inline=true);
end dormandPrinceStep;
