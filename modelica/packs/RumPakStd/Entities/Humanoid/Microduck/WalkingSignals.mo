// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humanoid.Microduck;
model WalkingSignals "Walking policy and visualization signals from the articulated MicroDuck state"
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  parameter A.Geometry rig = A.geometry();
  parameter Real standingHeight(unit="m") = 0.11812345278128612 "Upright trunk height above the spawn surface";
  parameter Real spawnElevation(unit="m") = 0 "Elevation of the original spawn surface in the plant frame";
  input Real position[A.positions] = cat(1,{0,0,spawnElevation+standingHeight,1,0,0,0},A.home);
  input Real velocity[A.dofs] = zeros(A.dofs);
  input Real forwardVelocity = 0;
  input Real lateralVelocity = 0;
  input Real steeringRate = 0;
  input Real policyAction[14] = zeros(14);
  input Real previousPolicyAction[14] = zeros(14);
  input Real previousCommand[3] = zeros(3);
  input Boolean hasPreviousPositionCommand = false;
  input Real previousPositionCommand[15] = zeros(15);
  output Real bodyPosition[15,3](each unit="m");
  output Real bodyRotation[15,3,3] "World-from-body rotations in the MicroDuck viewer link order";
  output Real groundProbe[17,3](each unit="m");
  output Real poseFallen;
  output Real jointPosition[15](each unit="rad");
  output Real jointVelocity[15](each unit="rad/s");
  output Real policyJointHome[14](each unit="rad");
  output Real policyObservation[61];
  output Real positionCommand[15](each unit="rad");
  output Real filteredCommand[3];
protected
  constant Integer policyJoint[14] = {1,2,3,4,5,6,7,8,9,11,12,13,14,15};
  constant Real soleOffset[3] = {0,-0.0238146,-0.0140852} "Origin of each sole mount in its foot frame";
  Real linkPosition[A.bodies,3];
  Real linkRotation[A.bodies,3,3];
  RumPakStd.Entities.Humanoid.Microduck.PolicyInterface control(
    forwardVelocity=forwardVelocity, lateralVelocity=lateralVelocity, steeringRate=steeringRate,
    trunkGyro=velocity[4:6], gravityRow=bodyRotation[1,3,:],
    jointPosition=jointPosition, jointVelocity=jointVelocity, policyHome=policyJointHome,
    policyHalfRange={(A.maximum[policyJoint[i]]-A.minimum[policyJoint[i]])/2 for i in 1:14},
    policyAction=policyAction, previousPolicyAction=previousPolicyAction, previousCommand=previousCommand,
    hasPreviousPositionCommand=hasPreviousPositionCommand, previousPositionCommand=previousPositionCommand);
equation
  (linkPosition,linkRotation,) = A.pose(rig,position);
  for i in 1:15 loop
    bodyPosition[i,:] = linkPosition[A.viewerBody[i],:];
    bodyRotation[i,:,:] = linkRotation[A.viewerBody[i],:,:];
    groundProbe[i+2,:] = bodyPosition[i,:];
  end for;
  groundProbe[1,:] = bodyPosition[6,:] + bodyRotation[6,:,:]*soleOffset;
  groundProbe[2,:] = bodyPosition[15,:] + bodyRotation[15,:,:]*soleOffset;
  poseFallen = if noEvent(position[3]-spawnElevation < standingHeight/2) then 1.0 else 0.0;
  jointPosition = position[8:22] + {if i == A.jawJoint then A.jawDisplayOffset else 0 for i in 1:15};
  jointVelocity = velocity[7:21];
  policyJointHome = {A.home[policyJoint[i]] for i in 1:14};
  policyObservation = control.policyObservation;
  positionCommand = control.positionCommand;
  filteredCommand = control.filteredCommand;
end WalkingSignals;
