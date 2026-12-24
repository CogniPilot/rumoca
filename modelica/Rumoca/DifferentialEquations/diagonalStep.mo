// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function diagonalStep "Adaptive stiffly accurate explicit-first SDIRK integration"
  extends AcceptedStep;
  input RightHandSideJacobian linearize;
  input Real a[:,size(a,1)] "Explicit first row and common nonzero diagonal thereafter";
  input Real c[size(a,1)] "Time fractions, starting at zero and ending at one";
  input Real d[size(a,1)] "Difference of main and embedded weights";
  input Integer errorOrder(min=1);
  input Boolean smoothError=false "Use the stiff correction of the embedded estimate";
protected
  Real first[size(x,1)], J[size(x,1),size(x,1)], tolerance[size(x,1)], error[size(x,1)];
  Real trial, norm;
  Boolean converged;
algorithm
  xNext := x;
  acceptedStep := 0;
  suggestedStep := h;
  dense := zeros(size(x,1),4);
  endDerivative := zeros(size(x,1));
  endDerivativeAvailable := false;
  if size(x,1) == 0 or size(a,1) < 2 or not (t+h > t and rtol >= 0
      and min(atol) > 0 and errorOrder >= 1) then
    return;
  end if;
  first := if reuseStartDerivative then startDerivative else f(t,x);
  J := linearize(t,x);
  tolerance := 0.01*(atol + rtol*abs(x));
  for attempt in 1:maxTrials loop
    trial := suggestedStep;
    if not (t+trial > t) then
      break;
    end if;
    (xNext,error,endDerivative,converged) := diagonalTrial(
      f,t,x,trial,first,J,tolerance,a,c,d,smoothError);
    norm := if converged then errorNorm(error,x,xNext,atol,rtol) else 1e300;
    suggestedStep := trial*(if not converged then 0.5 else if norm == 0 then 4
      else min(4,max(0.2,0.9*norm^(-1.0/errorOrder))));
    if norm <= 1 then
      acceptedStep := trial;
      endDerivativeAvailable := true;
      dense := hermiteStep(x,xNext,first,endDerivative,trial);
      return;
    end if;
  end for;
  xNext := x;
  endDerivative := zeros(size(x,1));
  annotation (Documentation(info="<html>
<p>Advance a stiffly accurate, explicit-first diagonally implicit
Runge&ndash;Kutta tableau. The stage matrix uses the common diagonal
coefficient with the state Jacobian at the start of the step. A failed
stage reduces the trial duration. On acceptance the last stage provides
the endpoint derivative for cubic Hermite interpolation.</p>
</html>"));
end diagonalStep;
