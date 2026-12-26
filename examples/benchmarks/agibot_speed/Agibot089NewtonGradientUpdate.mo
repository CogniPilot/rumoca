// SPDX-License-Identifier: Apache-2.0
// Retained gradient update follows MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089NewtonGradientUpdate "Gradient scale and reduction state after the Newton line search"
  import Stages = Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages;

  input Real scale = 1, norm = 0, decrement = 0, alpha = 0;
  input Boolean changed = false;
  output Real nextScale, nextNorm, nextDecrement;
protected
  function prepare "Select the reset values or the retained direction"
    input Real scale, alpha;
    input Boolean changed;
    output Real nextScale, initialRatio;
    output Boolean divide;
  algorithm
    nextScale := if changed then 1 else scale - alpha;
    initialRatio := 0;
    divide := not changed and scale <> 0;
  end prepare;

  function quotient "Only called for nonzero scale"
    input Real nextScale, scale;
    output Real ratio;
  algorithm
    ratio := nextScale/scale;
  end quotient;

  function update
    input Real scale, norm, decrement, alpha;
    input Boolean changed;
    output Real nextScale, nextNorm, nextDecrement;
  protected
    Real ratio, ratioSquared;
    Boolean divide;
  algorithm
    (nextScale, ratio, divide) := prepare(scale, alpha, changed);
    if changed then
      nextNorm := ratio;
      nextDecrement := ratio;
    else
      if divide then
        ratio := quotient(nextScale, scale);
      end if;
      ratioSquared := Stages.scaleEntry({ratio, ratio});
      nextNorm := Stages.scaleEntry({norm, ratioSquared});
      nextDecrement := Stages.scaleEntry({decrement, ratioSquared});
    end if;
  end update;
equation
  (nextScale, nextNorm, nextDecrement) = update(scale, norm, decrement, alpha, changed);
end Agibot089NewtonGradientUpdate;
