// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model BDFTests "Adaptive BDF controller and implicit iteration decisions"
  import C = Rumoca.DifferentialEquations.BDF;
  function checkGrids "Exercise the controller across changes of grid and trial kind"
    import C = Rumoca.DifferentialEquations.BDF;
    input Real h;
    output Boolean ok;
  protected
    Integer degree;
    Real width;
    Boolean flag;
  algorithm
    (degree,width,flag) := C.rejectedGrid(2,h,2,false,false,0,false,true,h/4,true);
    ok := degree == 1 and width == h/4 and flag;
    (degree,width,flag) := C.rejectedGrid(3,h,0,true,true,2,true,false,h,true);
    ok := ok and degree == 3 and width == h and not flag;
    (degree,width,flag) := C.rejectedGrid(4,h,1.01,true,false,0,false,false,h,true);
    ok := ok and degree == 4 and width == h/2 and not flag;
    (flag,width) := C.checkGrowth(0,h,h/4,h/2);
    ok := ok and flag and width == h/4;
    (flag,width) := C.checkGrowth(0,h,h,h);
    ok := ok and not flag and width == h;
    (degree,width,flag) := C.acceptedGrid(zeros(8,1),{1},1,ones(5),
      1,1,h,0,0,1,false,0,false,0,false,0);
    ok := ok and degree == 1 and width == h and not flag;
    (degree,width,flag) := C.acceptedGrid(zeros(8,1),{1},1,ones(5),
      1,2,h,0.5,0.5,1,false,0,false,0,true,2*h);
    ok := ok and degree == 2 and width == 2*h and flag;
    (degree,width,flag) := C.acceptedGrid(zeros(8,1),{1},1,ones(5),
      5,6,h,0,0,1,false,0,false,0,false,0);
    ok := ok and degree == 5 and width == 5*h and not flag;
  end checkGrids;

  function checkSeries
    import C = Rumoca.DifferentialEquations.BDF;
    input Real h;
    output Boolean ok;
  protected
    Real polynomial[37,2], product[2], history[8,2], value, rate, transfer;
    Boolean valid;
    Real next;
  algorithm
    history := zeros(8,2);
    history[1,1] := 1;
    history[3,1] := 2;
    history[3,2] := -1;
    (polynomial,product) := C.series(history,{-1,1},h,{1,2},{1,1},{-1,1});
    (value,rate) := C.seriesValue(polynomial[:,1],1);
    (next,valid) := C.handoff(h,{rate,-rate},{-1,1},{value,1-value},{-value,value},
      {1,1},1e-6,0.01,0.1);
    transfer := C.coupledError(history,{0.9,0.1},{1e-6,-1e-6},{-1,1},{1,1},1e-6,
      0.01,h,0.5,{2},{1},{1});
    ok := C.tailResolved(polynomial,{1e-6,1e-6},h,1) and abs(value-exp(-h)) < 1e-12
      and valid and next < 0 and transfer < 1e-16
      and C.historyNorm(history,{1,1},1,1,0.5) == 0.5;
  end checkSeries;
  Boolean seriesOK = checkSeries(0.125);
  Real delta[2], state[2], residual[2], correction[2];
  Boolean finite;
  Boolean gridsOK = checkGrids(0.125);
  parameter Real h = 0.125;
  Integer trials, failures, iterations, backtracks, depth;
  Integer retryOrder, order;
  Real retryStep, nextStep, damping, residualLimit, norm, defect;
  parameter Real edge = C.edge(C.edge(0,-3,true),-2,false);
  Boolean fixedMargin, accepted, secant, weak, converged, retire, valid;
  Real q[2,1], u[2,1], weights[2], direction[2], sampleValue, rate, error;
  Boolean independent, passed;
equation
  (delta,state) = C.update({1,2},{0.25,0},{-1,1},0.5);
  (residual,correction,finite) = C.shiftedSystem(0.5,2,{0.5,1},{-0.25,0.5},{-1,4});
  assert(delta[1] == -0.25 and delta[2] == 0.5 and state[1] == 0.75 and state[2] == 2.5,
    "Apply the damped correction to the prediction");
  assert(finite and residual[1] == -0.25
    and residual[2] == 0 and max(abs(residual-correction)) == 0, "Preserve the shifted residual");
  assert(seriesOK, "A decaying mode must preserve its complementary coordinate");
  assert(gridsOK, "Respect the available polynomial degree and the trial's growth limit");
  (q,u,weights,independent) = C.recordSecant(zeros(2,1),zeros(2,1),{0,0},{1,1},
    0.01,{2,0},{0,0},{0,0},{4,0});
  direction = C.direction(q,u,weights,{1,2});
  (sampleValue,rate) = C.seriesValue({1,2,3},0.5);
  (error,passed) = C.acceptance(0.1,0.6,1.2);
  assert(independent and direction[1] == 2 and direction[2] == 2, "Use the measured secant");
  assert(sampleValue == 2.75 and rate == 5, "Evaluate the series and derivative together");
  assert(not passed and error == 1.2, "A coupling defect alone can reject the trial");
  (trials,failures,iterations,backtracks,depth) = C.limits(2);
  (accepted,secant,damping) = C.chord(1,1,1,0.001,true);
  (weak,converged,residualLimit,retire) = C.convergence(0.001,0.0008,0.001,true,false,1,8);
  (retryOrder,retryStep) = C.retry(3,h,2,false);
  fixedMargin = C.errorMargin(h,h,true,{edge,0});
  (order,nextStep) = C.nextStep(2,h,0.5,0.5,0.5,0.5,0,1,false,10,false,0);
  norm = C.correctionNorm({1,1},{2,2},{1,1},1,0.5);
  (defect,valid) = C.midpoint(h,{1,2},{h,2*h},{1,2},{0,1},{1,1},0.01,0.1);
  assert(depth == 2 and iterations > backtracks and trials > failures, "Consistent work limits");
  assert(not accepted and secant and damping == 0.5, "An unreduced retained chord supplies a secant");
  assert(weak and converged and residualLimit == 0.001 and not retire, "Check a weak chord at the measured point");
  assert(retryOrder == 2 and retryStep == h/4, "Shorten the grid after two failures");
  assert(edge == -1 and fixedMargin and not C.errorMargin(h,h,true,{-1,1}), "Use all discs of the chord");
  assert(order == 3 and nextStep == 5*h, "Prefer the more accurate neighboring polynomial");
  assert(norm == 0.5 and valid and defect == 0, "A matching midpoint has zero defect");
end BDFTests;
