// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.


within Rumoca.ReinforcementLearning;
model TargetOperators "Action target operations around parallel batch reductions"
  input Real lossGradient[29]=zeros(29);
  input Real largest=0, middle=0, clipFactor=3;
  input Real stepRms=0.03, measuredRms=0, peak=0, squares=0;
  input Integer live=0, width=29;
  input Real ascent=0, length=0, limit=0;
  input Real actionScale=1, action=0, gain=0;
  output Real norm, ceiling, rms, multiplier, pair[2], clipped[29];
equation
  norm = ActionTargets.rowNorm(lossGradient);
  ceiling = ActionTargets.normLimit(largest,middle,clipFactor);
  rms = ActionTargets.physicalRms(peak,squares,live,width);
  multiplier = ActionTargets.stepGain(stepRms,measuredRms);
  pair = ActionTargets.coordinate(ascent,length,limit,actionScale,action,gain);
  clipped = ActionTargets.clipCotangent(lossGradient,length,limit);
end TargetOperators;
