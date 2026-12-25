// SPDX-License-Identifier: Apache-2.0
// Sparse warm start and Newton initialization from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089NewtonSetup "Start a warm, sparse Newton solve with a smooth acceleration available"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Stages = Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages;

  input Integer activeRows = 0;
  input Boolean done = false;
  input Boolean warmStart = true, smoothComputed = true;
  input Real scale = 1, norm = 0, decrement = 0, alpha = 0;
  input Boolean resetGradient = true;
  output Real initialScale, initialNorm, initialDecrement;
  output Boolean usePrevious, skip;
protected
  function skipEmpty "Retire each unconstrained world once"
    input Integer rows;
    input Boolean finished;
    output Boolean retire;
  algorithm
    retire := not finished and rows == 0;
  end skipEmpty;
equation
  usePrevious = Arithmetic.usePreviousAcceleration(activeRows, warmStart, smoothComputed);
  skip = skipEmpty(activeRows, done);
  (initialScale, initialNorm, initialDecrement) = Stages.update(scale, norm, decrement, alpha, resetGradient);
end Agibot089NewtonSetup;
