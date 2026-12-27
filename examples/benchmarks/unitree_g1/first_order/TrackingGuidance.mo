// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.


within Rumoca.ReinforcementLearning;
model TrackingGuidance "Continuous auxiliary return for planar velocity tracking"
  input Real residual[2](each unit="m/s")=zeros(2);
  constant Real width(unit="m/s")=1.0;
  Real accumulated(start=0, fixed=true);
equation
  der(accumulated) = 0.5*VelocityTracking.broadTracking(residual / width);
end TrackingGuidance;
