// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model NewtonScalingTests "Scaled Newton corrections, stopping tests and row certificates"
  function check
    import S = Rumoca.LinearAlgebra.NewtonScaling;
    input Real a;
    output Boolean ok;
  protected
    Real scales[3] = {a,0,-2};
    Real residual[3] = {2*a,-2,1};
    Real rhs[3], delta[3], norm, largest, weighted, rounding;
    Boolean valid, derived, accepted, significant, negligible;
    Integer rank;
  algorithm
    ok := S.effective(a) == a and S.effective(0) == 1 and S.effective(-1) == 1;
    ok := ok and S.coordinate(a,-3,1) == 3 and S.coordinate(-1,0,4) == 4;
    ok := ok and S.tolerance(0,a) == 2.2250738585072014e-308;
    ok := ok and S.tolerance(-0.25,a) == 0.5 and S.accepts(-0.5,a,0.25);
    ok := ok and not S.aboveFloor(0.125,0.5,0.25) and S.aboveFloor(-0.25,0.5,0.25)
      and S.scaledMagnitude(-2,0) == 2 and S.scaledMagnitude(-4,2) == 2;
    ok := ok and S.boundFraction(1,0,2,1,0.25) == 0.125 and S.boundFraction(0.5,1,0,1,0.25) == 0.5
      and S.checkedFraction(0) == 1 and S.checkedFraction(0.125) == 0.125;
    ok := ok and S.acceptsCorrection(-0.75,a,-3,0.25)
             and not S.acceptsCorrection(0.751,a,-3,0.25)
             and S.acceptsCorrection(-0.25,0,0,-0.25)
             and not S.acceptsCorrection(0.251,-a,0,0.25);
    ok := ok and S.agreesWithOrigin(-3.75,a,-3,0.25)
             and not S.agreesWithOrigin(-3.751,a,-3,0.25);
    (accepted,significant) := S.assess(residual,scales,2,0.5);
    ok := ok and accepted and significant;
    (accepted,significant) := S.assess(residual,scales,1.5,0.5);
    ok := ok and not accepted and not significant;
    // A strict floor excludes equality. A later failing entry must
    // revoke the significance of an earlier, admissible correction.
    (accepted,significant) := S.assess({0.5,0.25,0.0},scales,0.5,0.5);
    ok := ok and accepted and not significant;
    (accepted,significant) := S.assess({0.5,0.375,0.0},scales,0.5,0.5);
    ok := ok and accepted and significant;
    (accepted,significant) := S.assess({0.75,0.25,-0.75},scales,0.5,0.5);
    ok := ok and not accepted and not significant;
    (norm,valid) := S.residualNorm(residual,scales);
    ok := ok and valid and norm == 2;
    (norm,valid) := S.infinityNorm({-a,1,0});
    ok := ok and valid and norm == a;
    (negligible,significant) := S.classifyEntry(1e-12);
    ok := ok and negligible and not significant;
    (negligible,significant) := S.classifyEntry(-a);
    ok := ok and not negligible and significant;
    (norm,rank) := S.diagnosticRank({a,0.1,0.01},3,0.1);
    ok := ok and norm == 0.1 and rank == 1;
    rhs := S.scaleResidual(residual,scales);
    delta := S.unscale(rhs,scales);
    ok := ok and max(abs(rhs-{-2.0,2.0,-1.0})) == 0 and max(abs(delta+residual)) == 0;
    ok := ok and S.condition(-3,4,a) == -6 and S.condition(1,0,-1) == 1;

    (largest,weighted,derived) := S.measure(0,0,0,a);
    ok := ok and not derived and largest == 0.0 and weighted == 0.0;
    (largest,weighted,derived) := S.measure(largest,weighted,-3,a);
    (largest,weighted,derived) := S.measure(largest,weighted,4,-1);
    ok := ok and derived and largest == 4 and weighted == 6;
    rounding := S.roundingError(0.0,-1,a);
    ok := ok and rounding == 4.440892098500626e-16;
    ok := ok and S.certificationCap(1,rounding,rounding/2,weighted) == 2;
    ok := ok and S.certificationCap(1,rounding,0,weighted) == weighted;
    ok := ok and S.certificationCap(1,0,0,weighted) == 1;
    ok := ok and S.originAccepted(largest,a,derived,1.5,weighted,0.25);
    ok := ok and not S.originAccepted(largest,a,false,0,weighted,0.25);
    ok := ok and S.originAccepted(0,a,false,0,weighted,0.25);
  end check;

  function checkSteps "Bound the first trial and stop when no component can move significantly"
    import S = Rumoca.LinearAlgebra.NewtonScaling;
    input Real a;
    output Boolean ok;
  protected
    Real alpha, nextAlpha, value;
    Boolean retry, valid, changed, accepted, settled;
  algorithm
    alpha := S.initialFraction({0.0,-4.0},{8.0,8.0},{a,-1.0},0.25);
    ok := alpha == 0.0625;
    (accepted,settled) := S.progress(a,1,0.25,false);
    ok := ok and accepted and not settled;
    (accepted,settled) := S.progress(a,1,0.25,true);
    ok := ok and not accepted and not settled;
    (accepted,settled) := S.progress(a,0.25,0.25,true);
    ok := ok and accepted and settled;
    alpha := S.initialFraction({4.0,0.0},{-8.0,0.0},{1.0,1.0},0.25);
    ok := ok and alpha == 0.125;
    (value,valid,changed) := S.trial(4.0,alpha,-8.0);
    ok := ok and valid and changed and value == 3.0;
    (value,valid,changed) := S.trial(1.0,alpha,1e-30);
    ok := ok and valid and not changed and value == 1.0;
    (nextAlpha,retry) := S.backtrack(1.0,{a,-1.0},{a,0.0},0.25);
    ok := ok and retry and nextAlpha == 0.5;
    (nextAlpha,retry) := S.backtrack(0.5,{a,-1.0},{a,0.0},0.25);
    ok := ok and not retry and nextAlpha == 0.25;
    (nextAlpha,retry) := S.backtrack(0.0,{a,-1.0},{a,0.0},0.0);
    ok := ok and not retry;
    ok := ok and S.sufficientDecrease(4,3,0.5,0.5)
             and not S.sufficientDecrease(4,3.01,0.5,0.5);
  end checkSteps;

  function checkAssignment
    import S = Rumoca.LinearAlgebra.NewtonScaling;
    input Real a;
    output Boolean ok;
  protected
    Real rowLimit, variableLimit, delta, probe, candidate;
    Boolean accepted, moved, settled, usable;
  algorithm
    (rowLimit,variableLimit) := S.assignmentLimits(1,a,1,4,0,0.25);
    ok := rowLimit == 2 and variableLimit == 0.5;
    (rowLimit,variableLimit) := S.assignmentLimits(1,a,a,1,0,0.25);
    ok := ok and rowLimit == 0.5 and variableLimit == 0.5;
    (accepted,moved,settled) := S.assignment(1e-14,0,0,1e-14,1e-6,1e-6,true);
    ok := ok and accepted and not moved and settled;
    (accepted,moved,settled) := S.assignment(1e-14,0,0,1,1e-6,1e-6,true);
    ok := ok and not accepted and moved and settled;
    (accepted,moved,settled) := S.assignment(1e-14,0,0,1e-14,1e-6,1e-6,false);
    ok := ok and not accepted and not moved and settled and S.decreases(-2,1,0.5);
    (delta,usable) := S.targetCorrection(a,0,1,0.25);
    ok := ok and not usable;
    (delta,usable) := S.targetCorrection(a,4,1,0.25);
    ok := ok and usable and delta == -0.5;
    probe := S.probePoint(a);
    (candidate,usable) := S.solveProbedRow(a,3,probe,6);
    ok := ok and usable and candidate == 1;
    (candidate,usable) := S.solveProbedRow(a,3,probe,3);
    ok := ok and not usable and candidate == a;
    (candidate,usable) := S.solveProbedRow(a,3,a,6);
    ok := ok and not usable and candidate == a;
    (candidate,usable) := S.solveProbedRow(a,3,a+2,9);
    ok := ok and usable and candidate == 1 and S.probePoint(2.0^53) < 2.0^53;
  end checkAssignment;

  parameter Real scale = 2;
  Boolean correct = check(scale);
  Boolean steps = checkSteps(scale);
  Boolean assignments = checkAssignment(scale);
equation
  assert(correct, "Newton scaling and convergence");
  assert(steps, "Scaled Newton step and line search");
  assert(assignments, "Distinguish isolated rows from full residual checks");
end NewtonScalingTests;
