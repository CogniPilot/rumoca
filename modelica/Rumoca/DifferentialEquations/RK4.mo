// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package RK4 "Classical fourth-order Runge–Kutta integration"
protected
  function weightedSlope "Classical RK4 endpoint weights"
    input Real slopes[4, :] "Derivatives at the four stages, in evaluation order";
    output Real meanSlope[size(slopes, 2)] "Weighted derivative for the endpoint";
  algorithm
    meanSlope := (slopes[1, :] + 2 * slopes[2, :] + 2 * slopes[3, :] + slopes[4, :]) / 6;
  end weightedSlope;

public
  function stagePoint "Request the next derivative evaluation, or return the endpoint at stage five"
    input Real t(unit="s") "Time at the start of the step";
    input Real x[:] "State at the start of the step";
    input Real h(unit="s") "Step duration";
    input Integer stage(min=1, max=5) "Stage to request, or five for the endpoint";
    input Real slopes[4, size(x, 1)] "Derivatives at completed stages, in evaluation order";
    output Real stageTime(unit="s");
    output Real stageState[size(x, 1)];
  algorithm
    assert(stage >= 1 and stage <= 5, "RK4 stage must lie between one and five");
    if stage == 1 then
      stageTime := t;
      stageState := x;
    elseif stage == 2 or stage == 3 then
      stageTime := t + h / 2;
      stageState := x + (h / 2) * slopes[stage - 1, :];
    elseif stage == 4 then
      stageTime := t + h;
      stageState := x + h * slopes[3, :];
    else
      stageTime := t + h;
      stageState := x + h * weightedSlope(slopes);
    end if;
  end stagePoint;

  function denseOutput "Cubic continuous extension of classical RK4 from its four stage derivatives"
    input Real slopes[4, :];
    output Real dense[size(slopes, 2), 4];
  protected
    Real meanSlope[size(slopes, 2)];
  algorithm
    meanSlope := weightedSlope(slopes);
    for i in 1:size(slopes, 2) loop
      dense[i, 1] := meanSlope[i];
      dense[i, 2] := slopes[1, i] - meanSlope[i];
      dense[i, 3] := meanSlope[i] - slopes[4, i] - dense[i, 2];
      dense[i, 4] := 0;
    end for;
  end denseOutput;

  function step "One classical fourth-order Runge-Kutta step with a cubic continuous extension"
    extends AcceptedStep;
  protected
    Real slopes[4, size(x, 1)];
  algorithm
    suggestedStep := h;
    endDerivative := zeros(size(x,1));
    endDerivativeAvailable := false;
    if not (h > 0 and t + h > t) then
      xNext := x;
      acceptedStep := 0;
      dense := zeros(size(x, 1), 4);
      return;
    end if;
    slopes[1, :] := if reuseStartDerivative then startDerivative else f(t, x);
    slopes[2, :] := f(t + h / 2, x + (h / 2) * slopes[1, :]);
    slopes[3, :] := f(t + h / 2, x + (h / 2) * slopes[2, :]);
    slopes[4, :] := f(t + h, x + h * slopes[3, :]);
    dense := denseOutput(slopes);
    xNext := x + h * dense[:, 1];
    acceptedStep := h;
    annotation (Inline=true, Documentation(info="<html>
<p>Every positive duration that advances time is taken as one fixed step.
The tolerance and retry arguments are part of the shared interface.</p>
<p>See Hairer, Nørsett and Wanner, <em>Solving Ordinary Differential Equations I</em>,
2nd edition, sections II.1 and II.6, for the method and its continuous extension.</p>
</html>"));
  end step;

  annotation (Documentation(info="<html>
<p>The classical four-stage Runge&ndash;Kutta method for a supplied right-hand side.
<a href='modelica://Rumoca.DifferentialEquations.RK4.step'>step</a> advances one
fixed duration through the common integrator interface. The cubic continuous
extension uses the same four stage derivatives.</p>
</html>"));
end RK4;
