// SPDX-License-Identifier: Apache-2.0
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
package FrictionLine "Shifted line objective for a dry-friction row"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function origin "Cost and two derivatives at the start of the ray"
    input Real residual, direction, loss, bound, weight;
    output Real terms[3];
  protected
    Real weightedDirection;
  algorithm
    if -bound < residual and residual < bound then
      weightedDirection := direction*weight;
      terms := {0.5*weight*residual*residual, weightedDirection*residual, direction*weightedDirection};
    elseif residual <= -bound then
      terms := {loss*fusedMultiplyAdd(-0.5, bound, -residual), -loss*direction, 0};
    else
      terms := {loss*fusedMultiplyAdd(-0.5, bound, residual), loss*direction, 0};
    end if;
  end origin;

  function shifted "Cost change and two derivatives at a trial point"
    input Real startResidual, projectedDirection, loss, bound, weight, alpha;
    output Real terms[3];
  protected
    Real delta, trial, lossDirection, weightedDirection, difference;
  algorithm
    delta := alpha*projectedDirection;
    trial := startResidual + delta;
    difference := costDifference(startResidual, delta, trial, loss, bound, weight);
    if -bound < trial and trial < bound then
      weightedDirection := projectedDirection*weight;
      terms := {difference, weightedDirection*trial, projectedDirection*weightedDirection};
    else
      lossDirection := loss*projectedDirection;
      terms := {difference, if trial <= -bound then -lossDirection else lossDirection, 0};
    end if;
  end shifted;

protected
  function costDifference "Compute cost change directly across the quadratic and linear regions"
    input Real residual, delta, trial, loss, bound, weight;
    output Real change;
  protected
    Boolean initialQuadratic, trialQuadratic;
    Real gap, magnitude, linear, halfWeight;
  algorithm
    initialQuadratic := -bound < residual and residual < bound;
    trialQuadratic := -bound < trial and trial < bound;
    halfWeight := 0.5*weight;
    if initialQuadratic and trialQuadratic then
      change := halfWeight*delta*(trial + residual);
    elseif residual <= -bound and trial <= -bound then
      change := -loss*delta;
    elseif residual >= bound and trial >= bound then
      change := loss*delta;
    elseif initialQuadratic then
      gap := if trial >= bound then bound - residual else bound + residual;
      linear := if trial >= bound then loss else -loss;
      change := fusedMultiplyAdd(linear, delta, -halfWeight*gap*gap);
    elseif trialQuadratic then
      magnitude := abs(trial);
      gap := bound - magnitude;
      if trial*residual >= 0 then
        linear := if residual >= bound then loss else -loss;
        change := fusedMultiplyAdd(linear, delta, halfWeight*gap*gap);
      else
        change := -fusedMultiplyAdd(halfWeight*gap, bound + magnitude, loss*(abs(residual) - bound));
      end if;
    else
      change := (if trial >= bound then loss else -loss)*(trial + residual);
    end if;
  end costDifference;

  annotation(Documentation(info = "<html>
<p>Evaluates the cost, slope, and curvature of the Warp dry-friction
penalty along a search ray. The shifted cost uses the distance to the
quadratic region's boundary when a trial crosses between regions.</p>
</html>"));
end FrictionLine;
