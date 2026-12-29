// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model DormandPrinceTests "Stage requests and adaptive control of an explicit step"
  import DP = Rumoca.DifferentialEquations.DormandPrince;
  import E = Rumoca.DifferentialEquations.EmbeddedMethods;
  import F = Rumoca.DifferentialEquations.FixedStep;
  import D = Rumoca.DifferentialEquations.DenseOutput;
  import MS = Rumoca.DifferentialEquations.MethodSelection;
  import T = Rumoca.LinearAlgebra.Transformations;

  function checkStages
    input Real h;
    output Boolean ok;
  protected
    Real times[6];
    Real k[2,7];
    Real y[2];
    Real err, jump;
    Boolean finite;
  algorithm
    times := DP.stageTimes(0,h);
    k := [2,2,2,2,2,2,2; -1,-1,-1,-1,-1,-1,-1];
    ok := true;
    for j in 2:7 loop
      y := DP.stagePoint({3,0},h,k,j);
      ok := ok and abs(y[1]-3-2*times[j-1]) < 1e-13 and abs(y[2]+times[j-1]) < 1e-13;
    end for;
    (err,jump,finite) := DP.estimate({3,0},y,h,k,{1,1},0,true);
    ok := ok and finite and err < 1e-13 and jump == 0;
    k[1,1] := 4;
    (err,jump,finite) := DP.estimate({3,0},y,h,k,{1,1},0,true);
    ok := ok and finite and jump > 0;
    (err,jump,finite) := DP.estimate({3,0},y,h,k,{1,1},0,false);
    ok := ok and finite and jump == 0;
  end checkStages;

  function polynomial
    input Real h;
    output Boolean ok;
  protected
    Real times[6], k[2,7], point[2];
  algorithm
    // The exact solution of x' = 3t² and y' = x is (t³,t⁴/4).
    times := DP.stageTimes(1,h);
    k := fill(0.0,2,7);
    k[1,1] := 3;
    k[2,1] := 1;
    for j in 2:7 loop
      point := DP.stagePoint({1,0.25},h,k,j);
      k[1,j] := 3*times[j-1]^2;
      k[2,j] := point[1];
    end for;
    ok := abs(point[1]-(1+h)^3) < 1e-12 and abs(point[2]-(1+h)^4/4) < 1e-12;
  end polynomial;

  function checkController
    input Real h;
    output Boolean ok;
  protected
    Real next, minimum;
    Boolean accepted, implicitPhase;
    Integer budget, denseOrder, skip, signals;
  algorithm
    (minimum,budget,denseOrder) := DP.limits();
    (next,accepted) := DP.adapt(h,0,0,minimum);
    ok := accepted and next == 5*h and budget == 8 and denseOrder == 4;
    (next,accepted) := DP.adapt(h,0,2,1e-12);
    ok := ok and not accepted and abs(next-0.45*h) < 1e-14;
    (next,accepted) := DP.propose(0,h/2,h,1e-12);
    ok := ok and accepted and next == h/2 and DP.discard(0,h,h) == h/4;
    (next,accepted) := DP.retake(0,h,0.8,1e-12);
    ok := ok and accepted and next == h/2;
    ok := ok and MS.fastRate(h,{1},{0},{10},{0},{1})
       and not MS.fastRate(h,{1},{1},{1},{1},{1});
    (skip,signals,implicitPhase) := MS.observe(0,2,h,{1},{1},{1},{1},{1});
    ok := ok and skip == 7 and signals == 0 and not implicitPhase;
    for i in 1:10 loop
      (skip,signals,implicitPhase) := MS.observe(skip,signals,h,{1},{0},{10},{0},{1});
      ok := ok and skip == max(0,7-i) and signals == max(0,i-7) and implicitPhase == (i == 10);
    end for;
  end checkController;

  function checkEmbeddedMethods
    input Real h;
    output Boolean ok;
  protected
    Real predict, correct, norm;
  algorithm
    predict := F.heunPredictor(1,h,1,1);
    correct := F.heunCorrector(1,h,0.5,1,0.5,predict);
    ok := predict == 1+h and abs(correct-(1+h+h*h/2)) < 1e-14;
    ok := ok and F.duration(1,predict) == h and predict == T.addEntry(1,h)
      and correct == D.endpoint(1,h,T.accumulate(T.scaleEntry(1,0.5),0.5,predict));
    norm := E.updateError(0,1,3,2,0.25);
    ok := ok and norm == 1 and E.accepted(norm) and not E.accepted(1.01)
       and E.updateError(norm,1,1,1,0.25) == norm
       and E.firstStep(2*h,h) == h and E.firstStep(h/2,h) == h/2
       and E.firstStep(0,h) == h
       and abs(E.stepFactor(8,-1/3,0.9,0.2,5)-0.45) < 1e-14
       and E.stepFactor(0,-1/5,0.9,0.2,5) == 5
       and E.stepFactor(1e10,-1/5,0.9,0.2,5) == 0.2;
  end checkEmbeddedMethods;

  parameter Real h = 0.5;
  Boolean stagesOK = checkStages(h);
  Boolean polynomialOK = polynomial(h);
  Boolean controlOK = checkController(h);
  Boolean embeddedOK = checkEmbeddedMethods(h);
equation
  assert(stagesOK,"Stage times, constant slopes and a jump at the initial point");
  assert(polynomialOK,"Polynomial solution from the retained stage derivatives");
  assert(controlOK,"Retry, clipping, discard, departure and automatic method selection");
  assert(embeddedOK,"Fixed and adaptive substeps, error scaling and controller bounds");
end DormandPrinceTests;
