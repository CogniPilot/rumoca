within Rumoca.Tests;
model DifferentialEquationTests "Explicit integrators on nonautonomous and decaying systems"
  import DE = Rumoca.DifferentialEquations;
  import MS = Rumoca.DifferentialEquations.MethodSelection;
  import PT = Rumoca.DifferentialEquations.PseudoTransient;
  import CS = Rumoca.Simulation.FMI3.CoSimulation;
  function polynomial
    extends DE.RightHandSide;
  algorithm
    dx := {3 * t ^ 2, x[1]};
  end polynomial;

  function decay
    extends DE.RightHandSide;
  algorithm
    dx := -x;
  end decay;

  Real rk[2];
  Real rkDense[2, 4];
  Real dp[2];
  Real embeddedError[2];
  Real dpDense[2, 4];
  Real bs[2];
  Real bsError[2];
  Real bsDense[2,4];
  Real bsMiddle[2];
  Real bsBounded[1];
  Real bsTime;
  Boolean bsAccepted;
  Real bsEndDerivative[1];
  Boolean bsEndAvailable;
  Real middle[2];
  Real rkMiddle[2];
  Real position[2], velocity[2];
  Real adaptive[2];
  Real adaptiveDense[2, 4];
  Real accepted;
  Real nextStep;
  Real bounded[1];
  Real boundedTime;
  Real boundedDense[1,4];
  Real boundedMiddle[1];
  Boolean boundedAccepted;
  Real boundedEndDerivative[1];
  Boolean boundedEndAvailable;
  Real fresh[1], reused[1], freshTime, reusedTime;
  Real rejected[1];
  Real rejectedTime;
  Real rejectedStep;
  Real rejectedDense[1,4];
  Boolean rejectedAccepted;
  Real rejectedEndDerivative[1];
  Boolean rejectedEndAvailable;
  Real fixedTime;
  Real fixedState[2];
  Boolean fixedAccepted;
  Boolean fixedEndAvailable;
equation
  (rk, , , rkDense) = DE.RK4.step(polynomial, 1, {1, 0.25}, 0.5, {1e-10, 1e-10}, 1e-10);
  (dp, embeddedError, dpDense) = DE.DormandPrince.trial(polynomial, 1, {1, 0.25}, 0.5);
  (bs,bsError,bsDense) = DE.BogackiShampine.trial(polynomial,1,{1,0.25},0.5);
  bsMiddle = DE.interpolateStep({1,0.25},0.5,bsDense,0.4);
  (bsBounded,bsTime,,,bsAccepted,bsEndDerivative,bsEndAvailable) = CS.proposeStep(
      function decay(),function DE.BogackiShampine.step(),0,{2},0.2,0.05,{1e-4},1e-6);
  middle = DE.interpolateStep({1, 0.25}, 0.5, dpDense, 0.4);
  (position,velocity) = DE.hermiteSample({1,-1},{1.5^3,-1.5^3},{3,-3},{6.75,-6.75},0.5,0.4);
  rkMiddle = DE.interpolateStep({1, 0.25}, 0.5, rkDense, 0.4);
  (adaptive, accepted, nextStep, adaptiveDense) = DE.DormandPrince.step(
      decay, 0, {1, 100}, 1, {1e-10, 1e-8}, 1e-10);
  (bounded,boundedTime,,boundedDense,boundedAccepted,boundedEndDerivative,boundedEndAvailable) = CS.proposeStep(
      function decay(),function DE.DormandPrince.step(),0,{2},0.2,0.05,{1e-9},1e-6);
  (fresh,freshTime) = CS.proposeStep(
      function decay(),function DE.DormandPrince.step(),boundedTime,bounded,0.05,0.1,{1e-9},1e-6);
  (reused,reusedTime) = CS.proposeStep(
      function decay(),function DE.DormandPrince.step(),boundedTime,bounded,0.05,0.1,{1e-9},1e-6,
      startDerivative=boundedEndDerivative,reuseStartDerivative=boundedEndAvailable);
  (rejected,rejectedTime,rejectedStep,rejectedDense,rejectedAccepted,rejectedEndDerivative,rejectedEndAvailable) = CS.proposeStep(
      function decay(),function DE.DormandPrince.step(),0,{2},1,1,{1e-10},1e-10,1);
  (fixedState,fixedTime,,,fixedAccepted,,fixedEndAvailable) = CS.proposeStep(
      function polynomial(),function DE.RK4.step(),1,{1,0.25},0.6,1.5,{1e-10,1e-10},1e-10);
  boundedMiddle = DE.interpolateStep({2},boundedTime,boundedDense,0.5);
  assert(MS.restartStep(1, 0, 8) == 2 and MS.restartStep(1, 0, 1.5) == 1.5
         and MS.restartStep(1, 0.25, 2) == 1 and MS.restartStep(1, 0, 0.2) == 1,
         "Explicit restart spacing respects the new Jacobian and one doubling");
  assert(max(abs(PT.rates(PT.rates({2,4},0),-8)-{2,8})) == 0,
      "Diagonal rates ignore zero entries and retain magnitudes");
  assert(PT.shiftedDiagonal(-1,PT.inverseStep({1,16},1,8)) == -3
      and PT.inverseStep({1,16},4,8) == 0, "The pseudo-transient shift vanishes for Newton");
  assert(abs(rk[1] - 1.5 ^ 3) < 1e-12 and abs(rk[2] - 1.5 ^ 4 / 4) < 1e-12, "RK4 endpoint");
  assert(max(abs(position-{1.2^3,-1.2^3})) < 1e-12 and max(abs(velocity-{4.32,-4.32})) < 1e-12,
    "Cubic Hermite position and signed velocity at interior time");
  assert(abs(rkMiddle[1] - 1.2 ^ 3) < 1e-12, "RK4 cubic extension at interior time");
  assert(max(abs(dp - rk)) < 1e-12 and max(abs(embeddedError)) < 1e-12, "Embedded pair endpoint");
  assert(abs(middle[1] - 1.2 ^ 3) < 1e-12 and abs(middle[2] - 1.2 ^ 4 / 4) < 1e-12,
      "Shampine quartic extension at interior time");
  assert(abs(bs[1] - 1.5 ^ 3) < 1e-12 and abs(bsError[1] + 1 / 64) < 1e-12
      and abs(bsMiddle[1] - 1.2 ^ 3) < 1e-12,
      "Bogacki-Shampine third-order endpoint, second-order estimate and cubic extension");
  assert(bsAccepted and bsTime == 0.05 and abs(bsBounded[1] - 2 * (1 - 0.05 + 0.05 ^ 2 / 2 - 0.05 ^ 3 / 6)) < 1e-12,
      "The Bogacki-Shampine method composes with the Co-Simulation boundary");
  assert(bsEndAvailable and bsEndDerivative[1] == -bsBounded[1], "Bogacki-Shampine returns its endpoint derivative");
  assert(accepted > 0 and accepted < 1 and nextStep > 0, "Retry from the initial point");
  assert(abs(adaptive[1] - exp(-accepted)) < 1e-10
      and abs(adaptive[2] - 100 * exp(-accepted)) < 1e-8, "Accepted trajectory after rejection");
  assert(boundedAccepted and boundedTime == 0.05 and abs(bounded[1] - 2 * exp(-0.05)) < 1e-9
      and abs(boundedMiddle[1] - 2 * exp(-0.025)) < 1e-9, "FMI Co-Simulation hard stop and dense output");
  assert(boundedEndAvailable and boundedEndDerivative[1] == -bounded[1] and fresh[1] == reused[1]
      and freshTime == reusedTime, "The endpoint derivative can start the next unchanged step");
  assert(not rejectedAccepted and rejectedTime == 0 and rejected[1] == 2
      and rejectedStep > 0 and rejectedStep < 1 and max(abs(rejectedDense)) == 0
      and not rejectedEndAvailable and rejectedEndDerivative[1] == 0,
      "A rejected FMI candidate leaves the accepted state and time intact");
  assert(fixedAccepted and fixedTime == 1.5 and max(abs(fixedState - rk)) < 1e-12 and not fixedEndAvailable,
      "An FMI composition uses the supplied integrator");
end DifferentialEquationTests;
