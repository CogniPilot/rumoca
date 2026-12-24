// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function adaptiveEmbeddedStep "Retry an embedded method from the accepted state"
  extends AcceptedStep;
  input EmbeddedTrial evaluateTrial;
  input Integer errorOrder(min=1) "Order of the leading term in the local error estimate";
protected
  Real firstDerivative[size(x,1)];
  Real error[size(x,1)];
  Real errorNorm;
  Real scaledError;
  Real trialStep;
  Boolean validSettings;
algorithm
  xNext := x;
  acceptedStep := 0;
  dense := zeros(size(x,1),4);
  endDerivative := zeros(size(x,1));
  endDerivativeAvailable := false;
  suggestedStep := h;
  trialStep := h;
  error := zeros(size(x,1));
  errorNorm := 0;
  validSettings := h > 0 and rtol >= 0 and maxTrials >= 1 and errorOrder >= 1;
  for i in 1:size(x,1) loop
    validSettings := validSettings and atol[i] > 0;
  end for;
  if not validSettings or not (t + h > t) then
    return;
  end if;
  firstDerivative := if reuseStartDerivative then startDerivative else f(t,x);
  for trial in 1:maxTrials loop
    trialStep := suggestedStep;
    if not (t + trialStep > t) then
      break;
    end if;
    (xNext,error,dense,endDerivative) := evaluateTrial(f,t,x,trialStep,firstDerivative,true);
    errorNorm := 0;
    for i in 1:size(x,1) loop
      scaledError := abs(error[i]) / (atol[i] + rtol * max(abs(x[i]),abs(xNext[i])));
      // An undefined error uses the smallest permitted contraction.
      errorNorm := max(errorNorm,if scaledError >= 0 then scaledError else (0.9 / 0.2) ^ errorOrder);
    end for;
    suggestedStep := trialStep * (if errorNorm == 0 then 5
      else min(5,max(0.2,0.9 * errorNorm ^ (-1.0 / errorOrder))));
    if errorNorm <= 1 then
      acceptedStep := trialStep;
      endDerivativeAvailable := true;
      return;
    end if;
  end for;
  xNext := x;
  dense := zeros(size(x,1),4);
  endDerivative := zeros(size(x,1));
  annotation (Inline=true, Documentation(info="<html>
<p>Repeat an <a href='modelica://Rumoca.DifferentialEquations.EmbeddedTrial'>embedded trial</a>
at reduced durations until its weighted error is acceptable or the
trial limit is reached. A rejection preserves the caller's state and time.</p>
</html>"));
end adaptiveEmbeddedStep;
