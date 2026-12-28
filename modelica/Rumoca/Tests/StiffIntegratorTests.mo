// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model StiffIntegratorTests "Published integrator orders, error control, and history"
  import DE = Rumoca.DifferentialEquations;

  function polynomial
    extends DE.RightHandSide;
  algorithm
    dx := {4*t^3, x[1]};
  end polynomial;

  function stiff
    extends DE.RightHandSide;
  algorithm
    dx := {-1000*(x[1]-cos(t))-sin(t)};
  end stiff;

  function jacobian
    extends DE.RightHandSideJacobian;
  algorithm
    jacobian := [-1000];
  end jacobian;

  function linearDecay
    extends DE.RightHandSide;
  algorithm
    dx := -10*x;
  end linearDecay;

  function affineTracking
    extends DE.RightHandSide;
  algorithm
    dx := {1-1000*(x[1]-t)};
  end affineTracking;

  Real tracked[1], trackingError[1];
  Boolean trackingSolved;
  Real rosEnd[1], rosEstimate[1];
  Boolean rosSolved;
  Real rejected[1], rejectedStep, retrySize;
  Boolean rejectedDerivativeAvailable;
  Real restartedEnd[1], restartedStep, freshEnd[1], freshStep;

  Real explicitEnd[2], explicitError[2], explicitDense[2,4], explicitMiddle[2];
  Real trEnd[1], trAccepted, trDense[1,4], trLast[1];
  Real esdirkEnd[1], esdirkAccepted, esdirkDense[1,4], esdirkLast[1];
  Real ndfEnd[1], ndfAccepted;
  Integer ndfNextOrder;
  Real ndfBase[1], ndfPredictor[1], ndfScale, ndfErrorCoefficient;
  Real bdfBase[1], bdfScale;
equation
  assert(max(abs(DE.BackwardDifferences.firstStep(1,0.2,1e-6)-{0.5,0.5})) < 1e-14
    and max(abs(DE.BackwardDifferences.firstStep(1,5000,1e-6)-{0.01,1.0})) < 1e-14,
    "The first step and grid safety use the same weighted rate probe");
  assert(max(abs(DE.BackwardDifferences.startGrid(1,0.2,1e-6,3)-{0.5,0.5,3})) < 1e-14
    and max(abs(DE.BackwardDifferences.startGrid(1,0,1e-6,3)-{1,0.5,0})) < 1e-14
    and max(abs(DE.BackwardDifferences.startGrid(1,5000,1e-6,3)-{0.01,1,0})) < 1e-14,
    "Only a resolved nonzero rate increment can propose a bounded quadratic trial");
  assert(abs(DE.BackwardDifferences.growthError(0.4,0.2)-sqrt(0.1)) < 1e-14
    and DE.BackwardDifferences.growthError(0.2,0.4) == 0.4,
    "Growth must retain evidence of a recent larger error on the same grid");
  assert(max(abs(DE.BackwardDifferences.startGrid(1,100,1e-6,1)
    -{sqrt(0.05/100),0.5,0.05^(1/3)})) < 1e-14,
    "A quadratic grid uses the starting error budget for a cubic local error");
  assert(abs(DE.BackwardDifferences.tangentProbe(0.01,5000,1e-6,2e5,0.001)-1e-5) < 1e-14
    and abs(DE.BackwardDifferences.tangentProbe(0.01,5000,1e-6,5e4,0.001)) < 1e-14
    and abs(DE.BackwardDifferences.tangentProbe(0.01,100,1e-6,2e5,0.001)) < 1e-14,
    "Reprobe only when the increment is unresolved and sensitive to correction error");
  assert(abs(DE.BackwardDifferences.supportedGrowth(10,7,0.5,5,3)-2) < 1e-14
    and abs(DE.BackwardDifferences.supportedGrowth(10,7,0.5,1.5,3)-1.5) < 1e-14,
    "The oldest backward node after regridding must follow the restart");
  assert(abs(DE.BackwardDifferences.curvatureGrid(1,8,3,1)-0.5) < 1e-14
    and abs(DE.BackwardDifferences.curvatureGrid(1,8,3,0.25)-3) < 1e-14
    and abs(DE.BackwardDifferences.curvatureGrid(1,0,0,2)) < 1e-14,
    "Only a quadratic trial spanning a fast time scale needs the curvature bound");
  assert(abs(DE.BackwardDifferences.forecastGrid(1,8,1,0.1)-0.5) < 1e-14
    and abs(DE.BackwardDifferences.forecastGrid(1,1,16,0.1)-0.25) < 1e-14
    and abs(DE.BackwardDifferences.forecastGrid(1,1,16,0.2)) < 1e-14,
    "State and excursion defects scale with different powers of the trial spacing");
  assert(max(abs(DE.BackwardDifferences.midpointDefect(
    1,1e-7,0,1,1,1e-6,1e-6,0.001)-{0.05,10})) < 1e-12
    and max(abs(DE.BackwardDifferences.forecastDefect(
      1,1,8e-7,-1,0,1e-6,1e-6,0.001)-{0.05,10})) < 1e-12,
    "The forecast and midpoint resolve a small excursion at either signed nominal");
  assert(max(abs(DE.BackwardDifferences.midpointDefect(
    1,1e-7,0,1,0,1e-6,1e-6,0.001)-{0.05,0.0025})) < 1e-12,
    "Motion from zero retains the ordinary error weight");
  assert(abs(DE.BackwardDifferences.errorMarginFactor(0.25,4,5,0.5)-0.9) < 1e-14
    and abs(DE.BackwardDifferences.stepFactor(0.25,1,5,0.5)-0.9) < 1e-14,
    "A fixed error margin carries first-order damping to higher orders");
  assert(max(abs(DE.BackwardDifferences.starterDifferences(0.5,0.25,3,4)-{1,1})) < 1e-14,
    "The startup polynomial preserves the initial slope when changing grid spacing");
  assert(abs(2.25 - 0.5*DE.BackwardDifferences.anchoredCurvature(1.25,0.25) - 1.5) < 1e-14,
    "Correcting a quadratic start must preserve the left derivative");
  assert(DE.BackwardDifferences.growthLimit(8,1,2,1) == 0.0625
    and DE.BackwardDifferences.growthLimit(8,3,4,1) == 0
    and DE.BackwardDifferences.growthLimit(8,0,0,5) == 0,
    "Only an isolated expanding mode bounds the step");
  assert(abs(DE.BackwardDifferences.gridStep(0.5, 1.1)-0.5) < 1e-14
    and abs(DE.BackwardDifferences.gridStep(0.5, 1.25)-0.625) < 1e-14
    and abs(DE.BackwardDifferences.gridStep(0.5, 1.8)-0.9) < 1e-14,
    "Small increases keep the current grid and larger ones use the permitted spacing");
  (explicitEnd,explicitError,explicitDense) = DE.Tsitouras.trial(
    function polynomial(),1,{1,0.2},0.5);
  explicitMiddle = DE.interpolateStep({1,0.2},0.5,explicitDense,0.4);
  (trEnd,trAccepted,,trDense,trLast) = DE.TRBDF2.step(
    function stiff(),0,{1},0.1,{1e-6},1e-6,linearize=function jacobian());
  (esdirkEnd,esdirkAccepted,,esdirkDense,esdirkLast) = DE.ESDIRK34.step(
    function stiff(),0,{1},0.1,{1e-6},1e-6,linearize=function jacobian());
  (ndfEnd,ndfAccepted,,,,,ndfNextOrder) = DE.NumericalDifferentiation.step(
    function stiff(),0,{1},0.01,{1e-6},1e-6,linearize=function jacobian(),
    pastTimes={-0.01,-0.02},pastStates=[cos(0.01);cos(0.02)],order=2);
  (ndfBase,ndfPredictor,ndfScale,ndfErrorCoefficient) = DE.NumericalDifferentiation.formula(
    {0,-1,-2},[0;1;4],{0},1);
  (bdfBase,,bdfScale) = DE.NumericalDifferentiation.formula(
    {0,-1,-2},[0;1;4],{0},1,false);
  (rosEnd,rosEstimate,rosSolved) = DE.Rosenbrock2.trial(
    function linearDecay(),0,{1},0.2,{-10},[-10]);
  (tracked,trackingError,trackingSolved) = DE.Rosenbrock2.trial(
    function affineTracking(),0,{0},0.25,{1},[-1000],{1000});
  assert(trackingSolved and abs(tracked[1]-0.25) < 1e-12 and abs(trackingError[1]) < 1e-12,
    "The augmented Rosenbrock stages exactly track an affine solution");
  (rejected,rejectedStep,retrySize,,,rejectedDerivativeAvailable) = DE.ESDIRK34.step(
    function stiff(),0,{2},0.1,{1e-12},1e-12,maxTrials=1,linearize=function jacobian());
  (restartedEnd,restartedStep) = DE.NumericalDifferentiation.step(
    function stiff(),0,{2},0.01,{1e-6},1e-6,linearize=function jacobian(),
    pastTimes={9,8},pastStates=[9;8],order=5,historyCount=0);
  (freshEnd,freshStep) = DE.NumericalDifferentiation.step(
    function stiff(),0,{2},0.01,{1e-6},1e-6,linearize=function jacobian(),
    pastTimes=fill(0.0,0),pastStates=zeros(0,1));
  assert(rosSolved and abs(rosEnd[1]-(1-2*(1-2*DE.Rosenbrock2.gamma))/
    (1+2*DE.Rosenbrock2.gamma)^2) < 1e-12, "Rosenbrock2 published stability function");
  assert(abs(rejected[1]-2) < 1e-14 and abs(rejectedStep) < 1e-14 and retrySize > 0 and retrySize < 0.1
    and not rejectedDerivativeAvailable,"An exhausted trial keeps the accepted state");
  assert(restartedStep > 0 and abs(restartedStep-freshStep) < 1e-14 and abs(restartedEnd[1]-freshEnd[1]) < 1e-14,
    "A BDF or NDF restart ignores invalidated history");
  assert(max(abs(explicitEnd-{1.5^4,1.5^5/5})) < 1e-11, "Tsitouras endpoint order");
  assert(abs(explicitMiddle[1]-1.2^4) < 1e-11, "Tsitouras quartic extension");
  assert(trAccepted > 0 and abs(trEnd[1]-cos(trAccepted)) < 1e-5
    and abs(trLast[1]-(-1000*(trEnd[1]-cos(trAccepted))-sin(trAccepted))) < 1e-11,
    "TR-BDF2 accepts a stiff step and returns its endpoint derivative");
  assert(esdirkAccepted > 0 and abs(esdirkEnd[1]-cos(esdirkAccepted)) < 1e-5
    and abs(esdirkLast[1]-(-1000*(esdirkEnd[1]-cos(esdirkAccepted))-sin(esdirkAccepted))) < 1e-11,
    "ESDIRK34 accepts a stiff step and returns its endpoint derivative");
  assert(ndfAccepted > 0 and abs(ndfEnd[1]-cos(ndfAccepted)) < 1e-5
    and ndfNextOrder >= 1 and ndfNextOrder <= 3, "NDF accepts a stiff step using history");
  assert(abs(ndfPredictor[1]-1) < 1e-13 and abs(ndfScale-0.6) < 1e-13
    and abs(ndfBase[1]+0.2) < 1e-13 and abs(ndfErrorCoefficient-1/6) < 1e-13,
    "Second-order NDF correction and predictor");
  assert(abs(bdfScale-2/3) < 1e-13 and abs(bdfBase[1]+1/3) < 1e-13,
    "Second-order BDF coefficients");
end StiffIntegratorTests;
