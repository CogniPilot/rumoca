// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine g1_engine/step.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/step.py
within Rumoca.MultiBodyLie;
package UnilateralNewton "Warm-started Newton solve for unilateral acceleration constraints"
  import Blocks = Rumoca.MultiBodyLie.PyramidBlocks;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;

  function reducePartials "Balanced sum matching the five reduction rounds of the split forward"
    input Real partials[32];
    output Real total;
  protected
    Real sums[32];
    Integer stride;
  algorithm
    sums := partials;
    stride := 16;
    for level in 1:5 loop
      for k in 1:16 loop
        if k > stride then
          break;
        end if;
        sums[k] := sums[k]+sums[k+stride];
      end for;
      stride := div(stride,2);
    end for;
    total := sums[1];
  end reducePartials;

  function innerProduct "Partition the terms by index before pairwise reduction"
    input Real a[:], b[size(a,1)];
    output Real result;
  protected
    Real sums[32];
    Integer k;
  algorithm
    sums := zeros(32);
    for j in 1:size(a,1) loop
      k := 1+mod(j-1,32);
      sums[k] := fma(a[j],b[j],sums[k]);
    end for;
    result := reducePartials(sums);
  end innerProduct;

  function rowProduct "Odd and even products of one row in ascending column order"
    input Real M[:,:], v[size(M,2)];
    input Integer i;
    output Real total;
  protected
    Real a, b;
  algorithm
    a := 0;
    b := 0;
    for j in 1:2:size(M,2)-1 loop
      a := fma(M[i,j],v[j],a);
      b := fma(M[i,j+1],v[j+1],b);
    end for;
    if mod(size(M,2),2) == 1 then
      a := fma(M[i,size(M,2)],v[size(M,2)],a);
    end if;
    total := a+b;
  end rowProduct;

  function matvec "Each row has an independent reduction"
    input Real M[:,:], v[size(M,2)];
    output Real result[size(M,1)];
  algorithm
    result := {rowProduct(M,v,i) for i in 1:size(M,1)};
  end matvec;

  function objective "Evaluate the primal cost and its gradient on the current active set"
    input Real forceError[:], deviation[size(forceError,1)];
    input Real J[:,3,:];
    input Integer column[size(J,1),size(J,3)], edges[size(J,1)];
    input Real mu[size(J,1)], weight[:], residual[size(weight,1)];
    input Integer rows;
    output Real cost;
    output Real gradient[size(forceError,1)];
  protected
    Real forces[size(weight,1)], sums[32];
    Integer k;
  algorithm
    sums := zeros(32);
    for i in 1:size(forceError,1) loop
      k := 1+mod(i-1,32);
      sums[k] := fma(0.5*forceError[i],deviation[i],sums[k]);
    end for;
    forces := zeros(size(weight,1));
    for r in 1:size(residual,1) loop
      if r > rows then
        break;
      end if;
      if residual[r] < 0 then
        forces[r] := -weight[r]*residual[r];
        k := 1+mod(r-1,32);
        // The reference selects the active row cost after rounding the square.
        sums[k] := sums[k]+0.5*weight[r]*residual[r]*residual[r];
      end if;
    end for;
    cost := reducePartials(sums);
    gradient := forceError-Blocks.pullback(J,column,edges,mu,forces,size(forceError,1));
  end objective;

  function lineSearch "Minimize the piecewise quadratic on the ray of a search direction"
    input Real linear;
    input Real curvature;
    input Real residual[:];
    input Real projected[size(residual,1)];
    input Real weight[size(residual,1)];
    input Integer rows;
    output Real alpha;
  protected
    Real lower, upper, trial, initialSlope, slope, second, x;
    Real slopes[32], curvatures[32];
    Integer lane;
    Boolean samePiece, newton;
    Boolean active[size(residual,1)];
  algorithm
    lower := 0;
    upper := 1e30;
    alpha := 0;
    initialSlope := 0;
    newton := false;
    active := fill(false,size(residual,1));
    for k in 1:40 loop
      slopes := zeros(32);
      curvatures := zeros(32);
      samePiece := newton;
      for r in 1:size(residual,1) loop
        if r > rows then
          break;
        end if;
        x := fma(alpha,projected[r],residual[r]);
        samePiece := samePiece and (active[r] == (x < 0));
        active[r] := x < 0;
        if active[r] then
          lane := 1+mod(r-1,32);
          slopes[lane] := fma(weight[r]*x,projected[r],slopes[lane]);
          curvatures[lane] := fma(weight[r]*projected[r],projected[r],curvatures[lane]);
        end if;
      end for;
      if samePiece then
        break;
      end if;
      slope := fma(alpha,curvature,reducePartials(slopes)+linear);
      second := reducePartials(curvatures)+curvature;
      if k == 1 then
        initialSlope := slope;
      end if;
      if initialSlope >= 0 or abs(slope) <= 1e-7*abs(initialSlope) then
        break;
      end if;
      if slope < 0 then
        lower := alpha;
      else
        upper := alpha;
      end if;
      trial := alpha-slope/second;
      newton := lower < trial and trial < upper;
      alpha := if newton then trial else if upper < 1e29 then
        0.5*(lower+upper) else 2*max(alpha,1e-6);
    end for;
  end lineSearch;

  function solve "Minimize the regularized unilateral contact and limit objective"
    replaceable function linearSolve = Rumoca.MultiBodyLie.ColumnCholesky.solve;
    input Real mass[:,:];
    input Real force[size(mass,1)];
    input Real warm[size(mass,1)];
    input Real J[:,3,:];
    input Integer column[size(J,1),size(J,3)], edges[size(J,1)];
    input Real mu[size(J,1)], weight[:], reference[size(weight,1)];
    input Integer rows "Only this prefix of the constraint arrays participates";
    input Real meanInertia;
    input Integer maxIterations = 10;
    input Real tolerance = 1e-8;
    input Integer limits = 0 "Leading diagonal constraint blocks";
    input Real smooth[size(mass,1)] = linearSolve(mass,force)
      "Acceleration of the unconstrained system, optionally supplied by the preceding stage";
    output Real acceleration[size(mass,1)] "Warm start for the following step";
    output Real momentumRate[size(mass,1)] "Mass times acceleration before implicit damping";
    output Integer iterations;
    output Real H[size(mass,1),size(mass,1)]
      "Lower factor used for the last search direction, or the input mass if no iterations ran";
  protected
    Real smoothRate[size(mass,1)], gradient[size(mass,1)];
    Real p[size(mass,1)], Mp[size(mass,1)];
    Real residual[size(weight,1)], smoothResidual[size(weight,1)], Jp[size(weight,1)];
    Real cost, trialCost, trialGradient[size(mass,1)], scale, alpha, updated;
    Boolean samePiece;
  algorithm
    assert(size(mass,2)==size(mass,1), "Expected a square mass");
    assert(0 <= rows and rows <= size(weight,1), "Invalid active constraint count");
    assert(meanInertia > 0 and tolerance >= 0, "Invalid Newton convergence scale");
    scale := 1/(size(mass,1)*meanInertia);
    smoothRate := matvec(mass,smooth);
    acceleration := warm;
    momentumRate := matvec(mass,warm);
    residual := Blocks.project(J,column,edges,mu,warm,size(weight,1))-reference;
    smoothResidual := Blocks.project(J,column,edges,mu,smooth,size(weight,1))-reference;
    (cost,gradient) := objective(momentumRate-force,warm-smooth,J,column,edges,mu,weight,residual,rows);
    (trialCost,trialGradient) := objective(smoothRate-force,zeros(size(mass,1)),J,column,edges,mu,weight,smoothResidual,rows);
    if trialCost <= cost then
      acceleration := smooth;
      momentumRate := smoothRate;
      residual := smoothResidual;
      cost := trialCost;
      gradient := trialGradient;
    end if;
    iterations := 0;
    samePiece := false;
    H := mass;
    for k in 1:maxIterations loop
      if samePiece then
        p := Rumoca.MultiBodyLie.ColumnCholesky.solveFactored(H,-gradient);
      else
        (p,H) := linearSolve(Blocks.hessian(mass,J,column,edges,mu,weight,residual,limits),-gradient);
      end if;
      Mp := matvec(mass,p);
      Jp := Blocks.project(J,column,edges,mu,p,size(weight,1));
      alpha := lineSearch(innerProduct(momentumRate-force,p),innerProduct(p,Mp),
        residual,Jp,weight,rows);
      for i in 1:size(mass,1) loop
        acceleration[i] := fma(alpha,p[i],acceleration[i]);
        momentumRate[i] := fma(alpha,Mp[i],momentumRate[i]);
      end for;
      samePiece := true;
      for r in 1:size(weight,1) loop
        if r > rows then
          break;
        end if;
        updated := fma(alpha,Jp[r],residual[r]);
        samePiece := samePiece and ((residual[r] < 0) == (updated < 0));
        residual[r] := updated;
      end for;
      (trialCost,gradient) := objective(momentumRate-force,acceleration-smooth,J,column,edges,mu,weight,residual,rows);
      iterations := k;
      if scale*(cost-trialCost) < tolerance or scale*sqrt(innerProduct(gradient,gradient)) < tolerance then
        break;
      end if;
      cost := trialCost;
    end for;
  end solve;

  annotation(Documentation(info="<html>
<p>The contact residual is J a - a_ref. Only negative residuals contribute
to the quadratic penalty. Each edge of a friction pyramid and each side
of a unilateral joint limit is a separate row. The warm acceleration is
compared to the free acceleration before the Newton iterations.</p>
<p>See <a href=\"https://arxiv.org/pdf/2612.14423#page=3\">Lu, Yao, Zhu, Lai and Chen,
NablaEngine (2026), section II-C</a> for factor reuse when the active
pieces are unchanged. The comparison here uses row signs at both ends of
the step within one solve. A new call starts from a newly supplied mass matrix.</p>
<p>Modelica implementation of the piecewise-quadratic Newton procedure in
<a href=\"https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/step.py\">NablaEngine</a>,
with arbitrary state size and row count. Excludes bilateral and friction-loss rows.</p>
</html>"));
end UnilateralNewton;
