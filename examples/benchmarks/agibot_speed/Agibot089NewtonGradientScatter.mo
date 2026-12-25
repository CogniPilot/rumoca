// SPDX-License-Identifier: Apache-2.0
// Newton arithmetic from MuJoCo Warp 4.1.0, solver.py. Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089NewtonGradientScatter "One deterministic Newton gradient contribution per DOF"
  import Stages = Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages;
  input Real smoothForce = 0, constraintForce = 0, massForce = 0;
  output Real gradient, square;
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    (gradient, square) = Stages.gradientAndSquare(sample(smoothForce), sample(constraintForce), sample(massForce));
  end when;
end Agibot089NewtonGradientScatter;
