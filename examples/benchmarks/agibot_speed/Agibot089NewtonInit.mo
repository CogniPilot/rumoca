// SPDX-License-Identifier: Apache-2.0
// Sparse Newton initialization from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
model Agibot089NewtonInit "Initial acceleration and inertia scale for the sparse Newton solver"
  import Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;

  input Real smooth = 0, previous = 0, trace = 0, diagonal = 0;
  input Integer activeRows = 0;
  input Boolean warmStart = true, smoothComputed = true;
  output Real acceleration = NewtonArithmetic.initialAccelerationElement(smooth, previous, activeRows, warmStart, smoothComputed);
  output Real sum = NewtonArithmetic.addInertiaDiagonal(trace, diagonal);
  output Real scale = NewtonArithmetic.inverseInertiaTrace(trace);
end Agibot089NewtonInit;
