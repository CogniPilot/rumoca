// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Outdoor.Ocean;
model MicroDuckBoardwalkSystem "Articulated Ocean boardwalk walker with the Pollen policy interface on the plant clock"
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  import WalkingSignals = RumPakStd.Entities.Humanoid.Microduck.WalkingSignals;
  import Loads = RumPakStd.Worlds.Outdoor.Ocean.MicroDuckLoads;
  import Deck = RumPakStd.Worlds.Outdoor.Ocean.Boardwalk;
  parameter Real localOrigin[3](each unit="m") = zeros(3) "Ocean ENU position of the simulation origin";
  parameter Real spawnSurface[3](each unit="m") = Deck.origin + {0.12,0,0}
    "Ocean ENU location of the initial support surface";
  parameter Real standingHeight(unit="m") = 0.11812345278128612;
  input Real action[A.hinges] = A.closedAction;
  input Real policyPosition[A.hinges] = A.home;
  input Boolean usePolicyPosition = true;
  input Boolean usePolicyController = true;
  input Real forwardVelocity = 0;
  input Real lateralVelocity = 0;
  input Real steeringRate = 0;
  input Real policyAction[14] = zeros(14);
  input Real previousPolicyAction[14] = zeros(14);
  input Real previousCommand[3] = zeros(3);
  input Boolean hasPreviousPositionCommand = false;
  input Real previousPositionCommand[15] = zeros(15);
  input Real gripActive = 0;
  input Real gripTarget[3](each unit="m") = zeros(3);
  input Real gripVelocity[3](each unit="m/s") = zeros(3);
  input Real waterHeight(unit="m") = -1000;
  input Real windENU[3]=zeros(3) "Local air velocity in plant axes [m/s]";
  input Real waterVelocity[3](each unit="m/s") = zeros(3);
  input Real lidarRange[8,8](each unit="m") = fill(4,8,8);
  input Boolean lidarValid[8,8] = fill(false,8,8);
  input Real lidarTimestamp(unit="s") = 0;
  MicroDuckBoardwalkPlant plant(action=action, usePolicyPosition=usePolicyPosition,
    boardwalkOrigin=Deck.origin-localOrigin,
    initialPosition=cat(1,spawnSurface-localOrigin+{0,0,standingHeight},{1,0,0,0},A.home),
    gripActive=gripActive, gripTarget=gripTarget, gripVelocity=gripVelocity,
    waterHeight=waterHeight, waterVelocity=waterVelocity, windENU=windENU,
    policyPosition=if usePolicyController then signals.positionCommand else policyPosition);
  WalkingSignals signals(rig=plant.rig, position=plant.position, velocity=plant.velocity,
    standingHeight=standingHeight, spawnElevation=spawnSurface[3]-localOrigin[3],
    forwardVelocity=forwardVelocity, lateralVelocity=lateralVelocity, steeringRate=steeringRate,
    policyAction=policyAction, previousPolicyAction=previousPolicyAction, previousCommand=previousCommand,
    hasPreviousPositionCommand=hasPreviousPositionCommand, previousPositionCommand=previousPositionCommand);
  output Real bodyPosition[15,3] = signals.bodyPosition;
  output Real bodyRotation[15,3,3] = signals.bodyRotation;
  output Real groundProbe[17,3] = signals.groundProbe;
  output Real jointPosition[15] = signals.jointPosition;
  output Real jointVelocity[15] = signals.jointVelocity;
  output Real poseFallen = signals.poseFallen;
  output Real policyObservation[61] = signals.policyObservation;
  output Real positionCommand[15] = signals.positionCommand;
  output Real filteredCommand[3] = signals.filteredCommand;
  output Real policyJointHome[14] = signals.policyJointHome;
  output Real soleForce[2] = plant.soleForce;
  output Real nearestObstacle(unit="m") = min({if lidarValid[i,j] then lidarRange[i,j] else 4 for i in 1:8,j in 1:8});
  output Real commandedPosition[A.hinges](each unit="rad");
  output Real gripForce[3](each unit="N");
  output Real gripUtilization;
  output Real beakVelocity[3](each unit="m/s");
  output Real gripCapacity(unit="N");
protected
  Real environmentEffort[A.dofs] "Generalized force corresponding to the current load telemetry";
  Real nativeTarget[A.hinges];
  Real linkPosition[A.bodies,3];
  Real linkRotation[A.bodies,3,3];
  Real jointAxis[A.hinges,3];
equation
  (nativeTarget,,,) = A.servoEffort(plant.rig.armature, plant.position[8:A.positions],
    plant.velocity[7:A.dofs], action, usePolicyPosition, plant.policyPosition);
  commandedPosition = nativeTarget + {if i == A.jawJoint then A.jawDisplayOffset else 0 for i in 1:A.hinges};
  (linkPosition,linkRotation,jointAxis) = A.pose(plant.rig,plant.position);
  (environmentEffort,gripForce,gripUtilization,beakVelocity,gripCapacity,,,,) = Loads.evaluate(
    plant.rig.jawLength, linkPosition, linkRotation, jointAxis, plant.velocity,
    gripActive, gripTarget, gripVelocity, waterHeight, waterVelocity, true, windENU);
end MicroDuckBoardwalkSystem;
