// SPDX-License-Identifier: Apache-2.0
model MicroDuckInertiaMotionProbe
  constant Integer hinges = 14;
  constant Integer robotBodies = 15;
  constant Integer robotDofs = 20;
  constant Integer dofs = 26;
  constant Integer positions = 28;
  constant Integer bodies = 17;

  input Real mountPosition[hinges,3] = zeros(hinges,3);
  input Real mountOrientation[hinges,4] = {{1,0,0,0} for i in 1:hinges};
  input Real axis[hinges,3] = {{0,0,1} for i in 1:hinges};
  input Real referencePosition[hinges] = zeros(hinges);
  input Real armature[hinges] = ones(hinges);
  input Real mass[robotBodies] = ones(robotBodies);
  input Real centerOfMass[robotBodies,3] = zeros(robotBodies,3);
  input Real principalAxes[robotBodies,4] = {{1,0,0,0} for i in 1:robotBodies};
  input Real principalInertia[robotBodies,3] = ones(robotBodies,3);
  input Real gravity[3] = {0,0,-9.81};
  input Real ballMass = 1;
  input Real ballInertia[3] = ones(3);
  input Real ballPrincipalAxes[4] = {1,0,0,0};

  input Real position[positions] = cat(1, {0,0,0,1}, zeros(20), {1,0,0,0});
  input Real velocity[dofs] = zeros(dofs);
  input Real damping[dofs] = zeros(dofs);
  input Real nonServoEffort[dofs] = zeros(dofs);
  input Real control[hinges] = zeros(hinges);
  input Integer servoDof[hinges] = {i + 6 for i in 1:hinges};
  input Real servoGear[hinges] = ones(hinges);
  input Real servoGain[hinges] = ones(hinges);
  input Real servoBias[hinges,3] = zeros(hinges,3);
  input Real servoControlRange[hinges,2] = {{-10,10} for i in 1:hinges};
  input Real servoForceRange[hinges,2] = {{-1,1} for i in 1:hinges};

  output Real massMatrix[dofs,dofs];
  output Real bias[dofs];
  output Real actuatorEffort[dofs];
  output Real freeAcceleration[dofs];
  output Real bodyPosition[bodies,3];
  output Real bodyRotation[bodies,3,3];
  output Real jointAnchor[bodies-1,3];
  output Real jointAxis[bodies-1,3];

  function arenaMotion "Evaluate articulated inertia, actuation and free acceleration in the arena frame"
    input Real mountPosition[hinges,3];
    input Real mount[hinges,3,3];
    input Real axis[hinges,3];
    input Real referencePosition[hinges];
    input Real armature[hinges];
    input Real spatialInertia[robotBodies,6,6];
    input Real gravity[3];
    input Real ballMass;
    input Real ballTensor[3,3];

    input Real position[positions];
    input Real velocity[dofs];
    input Real damping[dofs];
    input Real nonServoEffort[dofs];
    input Real control[hinges];
    input Integer servoDof[hinges];
    input Real servoGear[hinges];
    input Real servoGain[hinges];
    input Real servoBias[hinges,3];
    input Real servoControlRange[hinges,2];
    input Real servoForceRange[hinges,2];

    output Real massMatrix[dofs,dofs];
    output Real bias[dofs];
    output Real actuatorEffort[dofs];
    output Real freeAcceleration[dofs];
    output Real bodyPosition[bodies,3];
    output Real bodyRotation[bodies,3,3];
    output Real jointAnchor[bodies-1,3];
    output Real jointAxis[bodies-1,3];
  protected
    Real robotMatrix[robotDofs,robotDofs];
    Real robotBias[robotDofs];
    Real robotPosition[robotBodies,3];
    Real robotRotation[robotBodies,3,3];
    Real robotAxis[hinges,3];
  algorithm
    (robotMatrix, robotBias, robotPosition, robotRotation, robotAxis) :=
      MicroDuckTreeProbe.treeDynamics(mountPosition, mount, axis, referencePosition,
        armature, spatialInertia, gravity, position[1:3], position[4:7],
        position[8:21], velocity[1:robotDofs]);
    (massMatrix, bias, actuatorEffort, freeAcceleration, bodyPosition, bodyRotation, jointAnchor, jointAxis) :=
      MicroDuckFreeMotionProbe.freeMotion(robotMatrix, robotBias, robotPosition, robotRotation,
        robotAxis, gravity, ballMass, ballTensor, position, velocity, damping,
        nonServoEffort, control, servoDof, servoGear, servoGain, servoBias, servoControlRange,
        servoForceRange);
  end arenaMotion;
protected
  Real mount[hinges,3,3];
  Real spatialInertia[robotBodies,6,6];
  Real ballAxes[3,3];
  Real ballTensor[3,3];
equation
  (mount, spatialInertia) = MicroDuckTreeProbe.bodyGeometry(
    mountOrientation, mass, centerOfMass, principalAxes, principalInertia);
  ballAxes = Rumoca.LieGroups.SO3.Quat.to_DCM(ballPrincipalAxes);
  ballTensor = ballAxes * diagonal(ballInertia) * transpose(ballAxes);
  (massMatrix, bias, actuatorEffort, freeAcceleration, bodyPosition, bodyRotation, jointAnchor, jointAxis) =
    arenaMotion(mountPosition, mount, axis, referencePosition, armature, spatialInertia,
      gravity, ballMass, ballTensor, position, velocity, damping, nonServoEffort, control,
      servoDof, servoGear, servoGain, servoBias, servoControlRange, servoForceRange);
end MicroDuckInertiaMotionProbe;
