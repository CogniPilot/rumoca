// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package DormandPrince "Adaptive Dormand–Prince 5(4) integration"
  function trial "Dormand-Prince 5(4) endpoint, embedded error, and Shampine quartic extension"
    extends EmbeddedTrial;
  protected
    Real k1[size(x,1)];
    Real k2[size(x, 1)];
    Real k3[size(x, 1)];
    Real k4[size(x, 1)];
    Real k5[size(x, 1)];
    Real k6[size(x, 1)];
    Real slope[size(x, 1)];
  algorithm
    k1 := if useFirstDerivative then firstDerivative else f(t,x);
    k2 := f(t + h / 5, x + (h / 5) * k1);
    k3 := f(t + h * (3 / 10), x + h * ((3 / 40) * k1 + (9 / 40) * k2));
    k4 := f(t + h * (4 / 5), x + h * ((44 / 45) * k1 - (56 / 15) * k2 + (32 / 9) * k3));
    k5 := f(t + h * (8 / 9), x + h * ((19372 / 6561) * k1 - (25360 / 2187) * k2
        + (64448 / 6561) * k3 - (212 / 729) * k4));
    k6 := f(t + h, x + h * ((9017 / 3168) * k1 - (355 / 33) * k2 + (46732 / 5247) * k3
        + (49 / 176) * k4 - (5103 / 18656) * k5));
    slope := (35 / 384) * k1 + (500 / 1113) * k3 + (125 / 192) * k4 - (2187 / 6784) * k5 + (11 / 84) * k6;
    xNext := x + h * slope;
    endDerivative := f(t + h, xNext);
    error := h * ((71 / 57600) * k1 - (71 / 16695) * k3 + (71 / 1920) * k4 - (17253 / 339200) * k5
        + (22 / 525) * k6 - endDerivative / 40);
    for i in 1:size(x, 1) loop
      dense[i, 1] := slope[i];
      dense[i, 2] := k1[i] - slope[i];
      dense[i, 3] := slope[i] - endDerivative[i] - dense[i, 2];
      dense[i, 4] := -(12715105075.0 / 11282082432.0) * k1[i]
          + (87487479700.0 / 32700410799.0) * k3[i] - (10690763975.0 / 1880347072.0) * k4[i]
          + (701980252875.0 / 199316789632.0) * k5[i] - (1453857185.0 / 822651844.0) * k6[i]
          + (69997945.0 / 29380423.0) * endDerivative[i];
    end for;
    annotation(Inline=true, Documentation(info="<html><p>Dormand and Prince (1980),
    <a href=\"https://doi.org/10.1016/0771-050X(80)90013-3\">A family of embedded Runge-Kutta formulae</a>.
    Dense output uses Shampine (1986),
    <a href=\"https://doi.org/10.1090/S0025-5718-1986-0815836-3\">Some practical Runge-Kutta formulas</a>.</p></html>"));
  end trial;

  function step "Advance by one accepted Dormand-Prince 5(4) step"
    extends AcceptedStep;
  algorithm
    (xNext,acceptedStep,suggestedStep,dense,endDerivative,endDerivativeAvailable) := adaptiveEmbeddedStep(
      f,t,x,h,atol,rtol,maxTrials,startDerivative,reuseStartDerivative,function trial(),5);
    annotation(Inline=true);
  end step;

  annotation (Documentation(info="<html>
<p>Use <a href='modelica://Rumoca.DifferentialEquations.DormandPrince.step'>step</a>
with the <a href='modelica://Rumoca.DifferentialEquations.AcceptedStep'>accepted-step interface</a>.</p>
</html>"));
end DormandPrince;
