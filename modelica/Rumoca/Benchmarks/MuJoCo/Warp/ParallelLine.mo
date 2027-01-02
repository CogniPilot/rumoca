// SPDX-License-Identifier: Apache-2.0
// Adapted from MuJoCo Warp 3.8.1 solver.py, linesearch_parallel_fused,
// linesearch_parallel_best_alpha, constraint_update and _solver_iteration.
// Copyright 2025 The Newton Developers
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Benchmarks.MuJoCo.Warp;
package ParallelLine "Logarithmic line search with dry friction and unilateral rows"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function smooth
    input Real ma[:], force[size(ma,1)], acceleration[size(ma,1)];
    input Real freeAcceleration[size(ma,1)], search[size(ma,1)], mv[size(ma,1)];
    output Real polynomial[3];
  protected
    Real gauss, linear, quadratic, deviation;
  algorithm
    gauss := 0;
    linear := 0;
    quadratic := 0;
    for i in 1:size(ma,1) loop
      deviation := ma[i] - force[i];
      gauss := fusedMultiplyAdd(deviation,acceleration[i]-freeAcceleration[i],gauss);
      linear := fusedMultiplyAdd(search[i],deviation,linear);
      quadratic := fusedMultiplyAdd(0.5*search[i],mv[i],quadratic);
    end for;
    polynomial := {0.5*gauss,linear,quadratic};
  end smooth;

  function trial
    input Real smoothCost[3], rows[:,:], residual[size(rows,1)], direction[size(rows,1)];
    input Integer count, dryRows, lane, samples;
    input Real minimumStep;
    output Real result[2] "Step length and cost";
  protected
    Real alpha, cost, r, j, weight, force, threshold, x, q0, q1, q2, logMin;
  algorithm
    logMin := log(minimumStep);
    alpha := exp(fusedMultiplyAdd(lane,-logMin/(samples-1),logMin));
    cost := fusedMultiplyAdd(alpha*alpha,smoothCost[3],alpha*smoothCost[2]) + smoothCost[1];
    for i in 1:count loop
      r := residual[i];
      j := direction[i];
      x := fusedMultiplyAdd(alpha,j,r);
      if i <= dryRows or x < 0 then
        weight := rows[i,size(rows,2)-1];
        force := rows[i,size(rows,2)];
        threshold := force/weight;
        if i <= dryRows and x <= -threshold then
          q0 := force*(-0.5*threshold-r);
          q1 := -force*j;
          q2 := 0;
        elseif i <= dryRows and x >= threshold then
          q0 := force*(-0.5*threshold+r);
          q1 := force*j;
          q2 := 0;
        else
          q0 := 0.5*r*r*weight;
          q1 := j*r*weight;
          q2 := 0.5*j*j*weight;
        end if;
        cost := cost + (fusedMultiplyAdd(alpha*alpha,q2,alpha*q1) + q0);
      end if;
    end for;
    result := {alpha,cost};
  end trial;

  function best
    input Real trials[:,2];
    output Real alpha;
  protected
    Integer winner;
  algorithm
    winner := 1;
    for i in 2:size(trials,1) loop
      if trials[i,2] < trials[winner,2] then
        winner := i;
      end if;
    end for;
    alpha := trials[winner,1];
  end best;

  function objective
    input Real polynomial[3], rows[:,:], residual[size(rows,1)];
    input Integer count, dryRows;
    output Real cost;
  protected
    Real r, weight, force, threshold;
  algorithm
    cost := 0;
    for i in 1:count loop
      r := residual[i];
      weight := rows[i,size(rows,2)-1];
      force := rows[i,size(rows,2)];
      threshold := force/weight;
      if i <= dryRows and r <= -threshold then
        cost := cost - force*(0.5*threshold+r);
      elseif i <= dryRows and r >= threshold then
        cost := cost - force*(0.5*threshold-r);
      elseif i <= dryRows or r < 0 then
        cost := cost + 0.5*weight*r*r;
      end if;
    end for;
    cost := cost + polynomial[1];
  end objective;

  function advance
    input Real ray[1,2] "Step length and direction";
    input Real current;
    output Real value;
  algorithm
    value := fusedMultiplyAdd(ray[1,1],ray[1,2],current);
  end advance;

  function converged
    input Real previousCost, cost, squaredGradient, meanInertia, tolerance;
    input Integer dofs;
    output Boolean finished;
  protected
    Real denominator;
  algorithm
    denominator := meanInertia*dofs;
    finished := (previousCost-cost)/denominator < tolerance or sqrt(squaredGradient)/denominator < tolerance;
  end converged;
  annotation(Documentation(info="<html>
<p>Each row passed to
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.ParallelLine.best\">best</a> contains
a trial step length and its cost. Supply at least one trial. The result is the step
length with the lowest cost, with ties resolved in favour of the first row. Preserve
trial order when comparing two implementations.</p>
</html>"));
end ParallelLine;
