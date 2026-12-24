// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
model VelocityTask "Observation, actuator targets and reward for planar velocity tracking"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Tracking = Rumoca.ReinforcementLearning.VelocityTracking;
  input Real command[3] = zeros(3) "Forward and left speed in m/s, and yaw rate in rad/s";
  input Real rootQuat[4] = {1,0,0,0};
  input Real worldVelocity[3] = zeros(3);
  input Real rootAngularVelocity[3] = zeros(3);
  input Real jointPosition[29] = zeros(29) "Deployment joint order";
  input Real jointVelocity[29] = zeros(29);
  input Real standingPosition[29] = zeros(29);
  input Real actionScale[29] = ones(29);
  input Real action[29] = zeros(29) "Normalized setpoint offsets in deployment joint order";
  input Real fallen = 0;
  input Real gaitTime = 0;
  output Real observation[32];
  output Real target[29];
  output Real reward;
protected
  constant Integer legJoints[12] = 18:29 "Leg angles in the deployment layout";
  constant Integer observedLegRates[5] = {18,21,22,24,27};
  Real bodyVelocity[3];
  Real projectedGravity[3];
  Real trackingError[3];
  Real gaitPhase;
  Real velocityScore;
  Real tiltPenalty;
  Real actionPenalty;
equation
  bodyVelocity = Quat.rotate(Quat.inverse(rootQuat),worldVelocity);
  projectedGravity = Quat.rotate(Quat.inverse(rootQuat),{0,0,-1});
  gaitPhase = 4*Modelica.Constants.pi*gaitTime;
  observation = cat(1,{1},command,bodyVelocity,rootAngularVelocity,projectedGravity,
    jointPosition[legJoints]-standingPosition[legJoints],
    0.2*jointVelocity[observedLegRates],{sin(gaitPhase),cos(gaitPhase)});
  target = standingPosition + actionScale .* action;
  trackingError = Tracking.error(bodyVelocity,rootAngularVelocity,command);
  velocityScore = exp(-4*(trackingError[1]^2+trackingError[2]^2)-trackingError[3]^2);
  tiltPenalty = 0.5*(projectedGravity[1]^2+projectedGravity[2]^2);
  actionPenalty = 0.002*(action*action);
  reward = noEvent(if fallen > 0.5 then -2 else velocityScore - tiltPenalty - actionPenalty);
end VelocityTask;
