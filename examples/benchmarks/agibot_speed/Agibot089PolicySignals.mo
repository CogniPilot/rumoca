// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
within;
model Agibot089PolicySignals "Policy signals and direct motor drives for the SONIC 089 benchmark"
  import Actuators = RumPakStd.Entities.AgibotA3Ultra.SonicActuators;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  extends RumPakStd.Entities.AgibotA3Ultra.VelocityTask(
    final actionScale=fill(0.1,29));

  input Real rootHeight = 1.0;
  output Real terminal;
  output Real trainingReward;
  output Real motorEffort[29];
protected
  Real rotation[3,3] = Quat.to_DCM(Quat.normalize(rootQuat));
  Real driveEffort[29] = Actuators.stiffness .* (target-jointPosition) - Actuators.damping .* jointVelocity;
equation
  terminal = noEvent(if rootHeight<0.55 or (rootHeight<1.05 and rotation[3,3]<0.5) then 1 else 0);
  trainingReward = noEvent(if terminal>0.5 then -2 else reward);
  motorEffort = {min(Actuators.effortLimit[j],max(-Actuators.effortLimit[j],driveEffort[j])) for j in 1:29};
end Agibot089PolicySignals;
