// SPDX-License-Identifier: Apache-2.0
// Newton arithmetic from MuJoCo Warp 4.1.0, solver.py. Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089ResidentNewtonInit "Checked per-lane operations for the initial sparse Newton graph"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  extends Agibot089NewtonRows;
  input Real sparseJacobian[10640] = zeros(10640), rowForces[448] = zeros(448);
  input Integer sparseColumns[10640] = fill(0, 10640);
  input Integer constraintOffset[448] = fill(0, 448), constraintWidth[448] = fill(0, 448);
  input Integer groupHead[448] = fill(0, 448), groupRows[448] = fill(0, 448);
  input Integer groupCount = 0, frictionRow = -1, axis = 0;
  input Real smoothForce = 0, massForce = 0, constraintForce = 0;
  output Real initialConstraintForce, gradient, gradientNorm;
protected
  function gradientFromForces
    input Real forces[3] "Mass, smooth, and generalized constraint force";
    output Real value;
  algorithm
    value := Arithmetic.gradientElement(forces[1], forces[2], forces[3]);
  end gradientFromForces;
equation
  when tick then
    initialConstraintForce = Arithmetic.sparseConstraintForce(sample(sparseJacobian), sample(rowForces),
      sample(sparseColumns), sample(constraintOffset), sample(constraintWidth), sample(groupHead),
      sample(groupRows), sample(groupCount), sample(frictionRow), sample(axis));
    gradient = gradientFromForces({sample(massForce), sample(smoothForce), sample(constraintForce)});
    gradientNorm = Arithmetic.deterministicGradientNorm(sample(vector));
  end when;
end Agibot089ResidentNewtonInit;
