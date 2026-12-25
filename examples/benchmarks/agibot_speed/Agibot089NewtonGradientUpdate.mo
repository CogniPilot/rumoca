// SPDX-License-Identifier: Apache-2.0
// Retained gradient update follows MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089NewtonGradientUpdate "Gradient scale and reduction state after the Newton line search"
  import Stages = Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages;

  input Real scale = 1, norm = 0, decrement = 0, alpha = 0;
  input Boolean changed = false;
  output Real nextScale, nextNorm, nextDecrement;
equation
  (nextScale, nextNorm, nextDecrement) = Stages.update(scale, norm, decrement, alpha, changed);
end Agibot089NewtonGradientUpdate;
