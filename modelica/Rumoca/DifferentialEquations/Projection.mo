// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package Projection "Newton projection and selection of regular local state coordinates"
  record Settings "Projection budgets and acceptance rules shared by the numerical hosts"
    Real tolerance(min=0) = 1e-10 "Scaled residual and correction tolerance";
    Integer refreshIterations(min=1) = 32;
    Integer refinementIterations(min=1) = 32;
    Integer manifoldIterations(min=1) = 16;
    Real trustFraction(min=0,max=1) = 0.25 "Maximum relative displacement per coordinate";
    Integer trustIterations(min=1) = 4 "Extra sweeps for a trust-limited iteration";
    Integer tearIterations(min=1) = 64;
    Integer backtracks(min=1) = 24;
    Real sufficientDecrease(min=0,max=1) = 0.5 "Required reduction per unit step";
    Real correctionFloor(min=0,max=1) = 0.001 "Ignore roundoff-scale corrections after convergence";
    Real keepFraction(min=0,max=1) = 0.5 "Fraction of the original conditioning to retain";
    Real improvement(min=1) = 1.5 "Advantage required to switch to an alternate chart";
    Real regularMultiple(min=1) = 1e6 "Safety margin over numerical singularity";
  end Settings;

  model Defaults "Numerical settings for an algebraic projection"
    final parameter Settings projection;
  end Defaults;

  function keepThreshold "Trigger a search relative to the conditioning at the last switch"
    input Real reference;
    input Real fraction;
    output Real limit;
  algorithm
    limit := fraction*reference;
  end keepThreshold;

  function regularBound "Lower bound for a well-conditioned coordinate map"
    input Real threshold;
    input Real multiple;
    output Real bound;
  algorithm
    bound := threshold*multiple;
  end regularBound;

  function assessChart "Keep a well-conditioned basis and diagnose a fold before any switch"
    input Real sigma;
    input Real threshold;
    input Real keep;
    input Real multiple;
    output Real regular;
    output Boolean folded;
    output Boolean retained;
  algorithm
    regular := regularBound(threshold,multiple);
    folded := sigma < regular;
    retained := sigma >= keep and sigma >= regular;
  end assessChart;

  function preferChart "Require a regular alternative with hysteresis and favor the first tie"
    input Real current;
    input Real candidate;
    input Real threshold;
    input Real multiple;
    input Real improvement;
    input Boolean found;
    input Real best;
    output Boolean prefer;
  algorithm
    prefer := candidate > improvement*current and candidate >= regularBound(threshold,multiple)
      and (not found or candidate > best);
  end preferChart;
  annotation(Documentation(info="<html>
<p>Near a fold, coordinates that previously described the state may cease to determine it
locally.
<a href=\"modelica://Rumoca.DifferentialEquations.Projection.assessChart\">assessChart</a>
examines the current basis.
<a href=\"modelica://Rumoca.DifferentialEquations.Projection.preferChart\">preferChart</a>
uses hysteresis when choosing a regular alternative so small changes need not force
repeated switches.</p>
</html>"));
end Projection;
