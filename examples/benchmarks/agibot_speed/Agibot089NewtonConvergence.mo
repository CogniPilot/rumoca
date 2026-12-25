// SPDX-License-Identifier: Apache-2.0
// Solver decisions follow MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089NewtonConvergence "Newton termination and recovery of the generalized constraint force"
  import Stages = Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages;

  input Real inertia = 1, norm = 0, decrement = 0, improvement = 0, alpha = 0, tolerance = 1e-6;
  input Integer iteration = 0, limit = 100;
  input Real massAcceleration = 0, smoothForce = 0, gradient = 0, scale = 1;
  input Boolean active = false;
  output Integer nextIteration;
  output Boolean finished, overflow;
  output Real force;
equation
  (nextIteration, finished, overflow) = Stages.stopping(inertia, norm, decrement, improvement, alpha,
    tolerance, iteration, limit);
  force = Stages.recover(massAcceleration, smoothForce, gradient, scale, active);
end Agibot089NewtonConvergence;
