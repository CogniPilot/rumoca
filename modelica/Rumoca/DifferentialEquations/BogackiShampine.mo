// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package BogackiShampine "Adaptive Bogacki–Shampine 3(2) integration"
  function trial "Bogacki-Shampine 3(2) endpoint and cubic Hermite extension"
    import M = Rumoca.DifferentialEquations.EmbeddedMethods;
    extends EmbeddedTrial;
  protected
    Real k1[size(x,1)];
    Real k2[size(x,1)];
    Real k3[size(x,1)];
    Real slope[size(x,1)];
    Real lower[size(x,1)];
  algorithm
    k1 := if useFirstDerivative then firstDerivative else f(t,x);
    k2 := f(t + h*M.bsC[2],x + (h*M.bsA[2,1])*k1);
    k3 := f(t + h*M.bsC[3],x + (h*M.bsA[3,2])*k2);
    slope := M.bsA[4,1]*k1 + M.bsA[4,2]*k2 + M.bsA[4,3]*k3;
    xNext := x + h * slope;
    endDerivative := f(t + h,xNext);
    lower := x + h*(M.bsLow[1]*k1 + M.bsLow[2]*k2 + M.bsLow[3]*k3 + M.bsLow[4]*endDerivative);
    error := xNext - lower;
    for i in 1:size(x,1) loop
      dense[i,1] := slope[i];
      dense[i,2] := k1[i] - slope[i];
      dense[i,3] := slope[i] - endDerivative[i] - dense[i,2];
      dense[i,4] := 0;
    end for;
    annotation(Inline=true, Documentation(info="<html><p>Bogacki and Shampine (1989),
      <a href=\"https://doi.org/10.1016/0893-9659(89)90079-7\">A 3(2) pair of Runge-Kutta formulas</a>.</p></html>"));
  end trial;

  function step "Advance by one accepted Bogacki-Shampine 3(2) step"
    extends AcceptedStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) := adaptiveEmbeddedStep(
      f,t,x,h,atol,rtol,maxTrials,startDerivative,reuseStartDerivative,function trial(),EmbeddedMethods.bsOrder);
    annotation(Inline=true);
  end step;

  annotation (Documentation(info="<html>
<p>Use <a href='modelica://Rumoca.DifferentialEquations.BogackiShampine.step'>step</a>
with the <a href='modelica://Rumoca.DifferentialEquations.AcceptedStep'>accepted-step interface</a>.</p>
</html>"));
end BogackiShampine;
