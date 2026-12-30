// SPDX-License-Identifier: Apache-2.0
// Modelica adaptation of MuJoCo Warp 3.8.1 solver.py (_JTDAJ_sparse,
// update_gradient_h_incremental_sparse, update_constraint_efc,
// linesearch_prepare_quad, linesearch_parallel_fused, solve_done), and
// block_cholesky.py. Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
within;
model BacklashNewton "Sparse warm-started Newton operator set for Velocity2"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import State = Rumoca.Benchmarks.MuJoCo.ConstraintState;
  import Newton = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Cuda = Rumoca.Benchmarks.MuJoCo.Warp.Cuda;
  import Line = Rumoca.Benchmarks.MuJoCo.Warp.ParallelLine;

  function activeRow "Pyramidal contacts and limits are both unilateral"
    input Real residual, weight, loss;
    input Boolean dry;
    output Real row[3] "Force, state enum and cost contribution";
  protected
    Real force, cost, threshold;
    Integer state;
  algorithm
    (force,state) := Newton.scalarConstraint(residual,weight,loss,false,dry);
    threshold := loss/(if weight <> 0 then weight else 1e-15);
    if state == State.LinearNegative then
      cost := -loss*(0.5*threshold+residual);
    elseif state == State.LinearPositive then
      cost := -loss*(0.5*threshold-residual);
    elseif state == State.Quadratic then
      cost := 0.5*weight*residual*residual;
    else
      cost := 0;
    end if;
    row := {force,state,cost};
  end activeRow;

  function gradientNorm
    input Real ma, smoothForce, constraint;
    output Real term[2];
  algorithm
    term[1] := Newton.gradientElement(ma,smoothForce,constraint);
    term[2] := term[1]*term[1];
  end gradientNorm;

  function hessianProduct "Initial and incremental sparse products have distinct order"
    input Real first, second, weight;
    input Integer change "0 build, +1 enter, -1 exit the quadratic set";
    output Real value;
  algorithm
    if change == 0 then
      value := first*second*weight;
    else
      value := (if change > 0 then weight else -weight)*first*second;
    end if;
  end hessianProduct;

  function quadratic
    input Real start, direction, weight;
    output Real poly[3];
  algorithm
    poly := {0.5*start*start*weight,direction*start*weight,0.5*direction*direction*weight};
  end quadratic;

  function candidate
    input Integer lane;
    input Real minimumStep;
    output Real alpha;
  protected
    Real first;
  algorithm
    first := log(minimumStep);
    alpha := exp(fusedMultiplyAdd(lane,-first/49,first));
  end candidate;

  function score "One polynomial, accumulated in the original row order"
    input Real alpha, poly[3], start, direction, weight, loss;
    input Integer region "0 smooth, 1 dry, 2 unilateral";
    output Real contribution;
  protected
    Real probe, threshold, c[3];
  algorithm
    probe := fusedMultiplyAdd(alpha,direction,start);
    c := poly;
    if region == 1 then
      threshold := loss/(if weight <> 0 then weight else 1e-15);
      if probe <= -threshold then
        c := {loss*(-0.5*threshold-start),-loss*direction,0};
      elseif probe >= threshold then
        c := {loss*(-0.5*threshold+start),loss*direction,0};
      end if;
    end if;
    // CUDA 12.9 sm_86 contracts the two products of Warp's _eval_cost
    // differently inside the dry-friction and unilateral branches.
    contribution := if region == 2 and probe >= 0 then 0 else
      (if region == 1 then fusedMultiplyAdd(alpha*alpha,c[3],alpha*c[2])
       else fusedMultiplyAdd(alpha,c[2],alpha*alpha*c[3]))+c[1];
  end score;

  function plus
    input Real a,b;
    output Real result;
  algorithm
    result := a+b;
  end plus;

  function difference
    input Real a,b;
    output Real result;
  algorithm
    result := a-b;
  end difference;

  function product
    input Real a,b;
    output Real result;
  algorithm
    result := a*b;
  end product;

  function quotient
    input Real a,b;
    output Real result;
  algorithm
    result := a/b;
  end quotient;

  function pivot "cuSolverDx 16-column POTRF as instantiated by Warp 1.12.0"
    input Real diagonal;
    input Boolean lastColumn;
    output Real factor[2];
  algorithm
    // Only the last diagonal uses sqrt.rn. Previous columns also scale the
    // panel below the diagonal, using the same rsqrt.approx for both.
    if lastColumn then
      factor[1] := sqrt(diagonal);
      factor[2] := 1/factor[1];
    else
      factor[2] := Cuda.inverseSquareRoot(diagonal);
      factor[1] := diagonal*factor[2];
    end if;
  end pivot;

  input Real ma[34]=zeros(34), force[34]=zeros(34), acceleration[34]=zeros(34);
  input Real free[34]=zeros(34), search[34]=zeros(34), mv[34]=zeros(34);
  input Real r=0, v=0, weight=1, loss=0, trial[3]=zeros(3), rate=1;
  input Real previous=1, cost=0, norm=0, inertia=1, tolerance=1e-6;
  input Real direction[1,2]=zeros(1,2), minimumStep=1e-6;
  input Integer change=0, lane=0, kind=2, dofs=34;
  input Boolean dry=false, lastColumn=false;
  output Real row[3]=activeRow(r,weight,loss,dry);
  output Real grad[2]=gradientNorm(ma[1],force[1],row[1]);
  output Real h=hessianProduct(r,v,weight,change);
  output Real polynomial[3]=quadratic(r,v,weight);
  output Real alpha=candidate(lane,minimumStep);
  output Real trialCost=score(alpha,trial,r,v,weight,loss,kind);
  output Real smoothCost[3]=Line.smooth(ma,force,acceleration,free,search,mv);
  output Real updated=Line.advance(direction,r);
  output Boolean done=Line.converged(previous,cost,norm,inertia,tolerance,dofs);
  output Real total=plus(weight,rate), residual=difference(r,v), scaled=product(weight,rate);
  output Real ratio=quotient(rate,weight);
  output Real factor[2];
protected
  Clock tick=Clock(1,200);
equation
  when tick then
    factor=pivot(sample(weight),sample(lastColumn));
  end when;
end BacklashNewton;
