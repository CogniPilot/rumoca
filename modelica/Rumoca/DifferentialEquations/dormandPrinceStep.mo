within Rumoca.DifferentialEquations;
function dormandPrinceStep "Advance by one accepted step, retrying from the initial state on rejection"
  extends AcceptedStep;
protected
  Real error[size(x, 1)];
  Real errorNorm;
  Real scaledError;
  Real trialStep;
  Boolean validSettings;
algorithm
  xNext := x;
  acceptedStep := 0;
  dense := zeros(size(x, 1), 4);
  suggestedStep := h;
  trialStep := h;
  error := zeros(size(x, 1));
  errorNorm := 0;
  validSettings := h > 0 and rtol >= 0 and maxTrials >= 1;
  for i in 1:size(x, 1) loop
    validSettings := validSettings and atol[i] > 0;
  end for;
  if not validSettings then
    return;
  end if;
  for trial in 1:maxTrials loop
    trialStep := suggestedStep;
    if not (t + trialStep > t) then
      break;
    end if;
    (xNext, error, dense) := dormandPrinceTrial(f, t, x, trialStep);
    errorNorm := 0;
    for i in 1:size(x, 1) loop
      scaledError := abs(error[i])/(atol[i] + rtol*max(abs(x[i]), abs(xNext[i])));
      // An undefined error uses the smallest permitted contraction.
      errorNorm := max(errorNorm, if scaledError >= 0 then scaledError else (0.9/0.2)^5);
    end for;
    suggestedStep := trialStep*(if errorNorm == 0 then 5
        else min(5, max(0.2, 0.9*errorNorm^(-0.2))));
    if errorNorm <= 1 then
      acceptedStep := trialStep;
      return;
    end if;
  end for;
  xNext := x;
  dense := zeros(size(x, 1), 4);
  annotation(Inline = true);
end dormandPrinceStep;
