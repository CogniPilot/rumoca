// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package BackwardDifferences "Numerical differentiation in backward-difference coordinates"
  constant Real harmonic[5] = {1,3/2,11/6,25/12,137/60};
  constant Real modification[5] = {-0.185,-1/9,-0.0823,-0.0415,0};

  function coefficients "Harmonic sum, implicit weight and error coefficient at order k"
    input Integer k(min=1,max=5);
    input Boolean useNDF=true;
    output Real weights[3];
  protected
    Real kappa = if useNDF then modification[k] else 0;
  algorithm
    weights := {harmonic[k],harmonic[k]*(1-kappa),1/(k+1) + kappa*harmonic[k]};
  end coefficients;

  function stepFactor "Bounded step ratio from dimensionless local error"
    input Real norm;
    input Real degree;
    input Real growth=2;
    output Real factor;
  algorithm
    factor := if norm <= 0 then growth else min(growth,max(0.2,0.9*norm^(-1.0/(degree+1))));
  end stepFactor;

  function orderThreshold "Minimum suggested step to switch to a neighboring order"
    input Real current;
    output Real threshold;
  algorithm
    threshold := 1.15*current;
  end orderThreshold;

  function gridStep "Grow an accepted regular grid by a power of two"
    input Real h;
    input Real ratio "Step ratio permitted by the error estimate";
    output Real width;
  algorithm
    // A fixed grid reuses the shifted Jacobian and preserves the difference
    // table. Double only if the estimate supports a whole doubling.
    width := h*(if ratio >= 4 then 4 else if ratio >= 2 then 2 else 1);
  end gridStep;

  function basis "Next Newton basis polynomial and its derivative in units of h"
    input Real theta "Coordinate measured from the most recent sample in steps";
    input Real j "One-based degree";
    input Real previous[2] "Value and derivative for degree j-1";
    output Real next[2];
  protected
    Real shift = theta+(j-1);
  algorithm
    next := {shift*previous[1]/j, (previous[1]+shift*previous[2])/j};
  end basis;

  function predict "Accumulate a prediction and harmonic sum, one difference at a time"
    input Real sums[2];
    input Real difference;
    input Real harmonic;
    output Real next[2];
  algorithm
    next := {sums[1]+difference, sums[2]+harmonic*difference};
  end predict;

  function residual "Negative shifted residual in correction coordinates"
    input Real h;
    input Real alpha;
    input Real harmonicSum;
    input Real correction;
    input Real rate;
    output Real rhs;
  algorithm
    rhs := (h*rate-harmonicSum)/alpha-correction;
  end residual;

  function correct "Update the accumulated correction and recover the iterate"
    input Real prediction;
    input Real correction;
    input Real increment;
    input Real damping;
    output Real iteration[2];
  protected
    Real delta = correction+damping*increment;
  algorithm
    iteration := {delta,prediction+delta};
  end correct;

  function scaledSquare "Squared error in units of the tolerance at the tested point"
    input Real error;
    input Real value;
    input Real atol;
    input Real rtol;
    output Real square;
  protected
    Real scaled = error/(atol+rtol*abs(value));
  algorithm
    square := scaled*scaled;
  end scaledSquare;

  function defect "Native continuous extension's scaled derivative defect"
    input Real h;
    input Real polynomialRate "Polynomial derivative in units of h";
    input Real rate;
    output Real error;
  algorithm
    error := polynomialRate-h*rate;
  end defect;

  function newtonTolerance "Residual correction budget in units of local error"
    input Real rtol;
    input Real epsilon;
    output Real tolerance;
  algorithm
    tolerance := min(0.03,max(sqrt(rtol),10*epsilon/max(rtol,epsilon)));
  end newtonTolerance;

  function firstStep "Start from a forward Euler probe and its rate increment"
    input Real probe;
    input Real change "Weighted norm of h times the increment in the rate";
    output Real step;
  algorithm
    step := if change <= 0.5 then probe else probe*sqrt(0.5/change);
  end firstStep;

  function contraction "Adequate decrease of the norm in a damped chord iteration"
    input Real oldNorm;
    input Real damping;
    output Real bound;
  algorithm
    bound := (1-1e-4*damping)*oldNorm;
  end contraction;

  function rootMeanSquare "Combine the scaled component squares"
    input Real sumSquares;
    input Real count;
    output Real norm;
  algorithm
    norm := sqrt(sumSquares/count);
  end rootMeanSquare;

  annotation (Documentation(info="<html>
<p>For equally spaced samples, let D[j] be the backward difference of
order j at the latest sample. The predicting polynomial in step units is the
sum of D[j] times the basis polynomials, starting with basis {1,0}. Its value
at one is the sum of the differences. The NDF residual uses the harmonic
weights and implicit coefficient from
<a href=\"modelica://Rumoca.DifferentialEquations.NumericalDifferentiation\">NumericalDifferentiation</a>.
Solving for the correction from that prediction avoids subtracting two
nearby states to estimate local error. The same basis evaluates both the
continuous extension and its derivative.</p>
</html>"));
end BackwardDifferences;
