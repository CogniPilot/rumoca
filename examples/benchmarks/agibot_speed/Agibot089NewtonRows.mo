// SPDX-License-Identifier: Apache-2.0
// Newton arithmetic from MuJoCo Warp 4.1.0, solver.py. Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089NewtonRows "Initial acceleration, mass product, residual and row force"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Stages = Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages;

  input Real smooth = 0, previous = 0, aref = 0, resistance = 1, loss = 0;
  input Boolean warmStart = true, smoothComputed = true, equality = false, friction = false;
  input Integer activeRows = 0, entries = 0, row = 1;
  input Real mass[654] = zeros(654), vector[61] = zeros(61), coefficient[61] = zeros(61);
  input Integer rowOffset[62] = fill(0, 62), gather[1247] = fill(0, 1247), column[61] = fill(0, 61);
  input Real entryMass = 0, entryVector = 0, priorProduct = 0;
  output Real acceleration, massAcceleration, residual, rowForce;
  output Real massStep[1] "One ordered contribution when the launcher gathers the packed row";
  output Integer rowState;
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    acceleration = Arithmetic.initialAccelerationElement(sample(smooth), sample(previous), sample(activeRows),
      sample(warmStart), sample(smoothComputed));
    massAcceleration = Arithmetic.massProductRow(sample(mass), sample(rowOffset), sample(gather),
      sample(vector), sample(row));
    massStep = Stages.accumulateProduct(sample(entryMass), sample(entryVector), sample(priorProduct));
    residual = Arithmetic.sparseJacobianResidual(sample(coefficient), sample(column), sample(vector),
      sample(entries), sample(aref));
    (rowForce, rowState) = Arithmetic.scalarConstraint(residual, sample(resistance), sample(loss),
      sample(equality), sample(friction));
  end when;
end Agibot089NewtonRows;
