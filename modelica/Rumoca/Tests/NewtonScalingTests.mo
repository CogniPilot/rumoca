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
    Boolean valid, derived, accepted, significant;
  algorithm
    ok := S.effective(a) == a and S.effective(0) == 1 and S.effective(-1) == 1;
    ok := ok and S.coordinate(a,-3,1) == 3 and S.coordinate(-1,0,4) == 4;
    ok := ok and S.tolerance(0,a) == 2.2250738585072014e-308;
    ok := ok and S.tolerance(-0.25,a) == 0.5 and S.accepts(-0.5,a,0.25);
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

  parameter Real scale = 2;
  Boolean correct = check(scale);
equation
  assert(correct, "Newton scaling and convergence");
end NewtonScalingTests;
