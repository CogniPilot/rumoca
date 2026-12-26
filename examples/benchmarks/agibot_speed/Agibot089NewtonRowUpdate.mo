// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model Agibot089NewtonRowUpdate "Tracked scalar constraints for the sparse Newton schedule"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  input Real residual = 0, regularization = 1, frictionLoss = 0;
  input Boolean equalityRow = false, frictionRow = false;
  input Integer previousState = 0;
  output Real force;
  output Integer state;
  output Boolean quadraticChanged, stateChanged;
equation
  (force, state, quadraticChanged, stateChanged) = Arithmetic.trackedConstraint(
    residual, regularization, frictionLoss, equalityRow, frictionRow, previousState);
end Agibot089NewtonRowUpdate;
