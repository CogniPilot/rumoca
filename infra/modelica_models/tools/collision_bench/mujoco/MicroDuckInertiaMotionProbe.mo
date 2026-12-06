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
protected
  MicroDuckTreeProbe tree(mountPosition=mountPosition,
    mountOrientation=mountOrientation,
    axis=axis,
    referencePosition=referencePosition,
    armature=armature,
    mass=mass,
    centerOfMass=centerOfMass,
    principalAxes=principalAxes,
    principalInertia=principalInertia, gravity=gravity, trunkPosition=position[1:3],
    trunkOrientation=position[4:7], jointPosition=position[8:21], velocity=velocity[1:robotDofs]);
  MicroDuckFreeMotionProbe motion(gravity=gravity,
    ballMass=ballMass,
    ballInertia=ballInertia,
    ballPrincipalAxes=ballPrincipalAxes,
    position=position,
    velocity=velocity,
    damping=damping,
    nonServoEffort=nonServoEffort,
    control=control,
    servoDof=servoDof,
    servoGear=servoGear,
    servoGain=servoGain,
    servoBias=servoBias,
    servoControlRange=servoControlRange,
    servoForceRange=servoForceRange,
    robotMassMatrix=tree.massMatrix, robotBias=tree.bias, robotPosition=tree.bodyPosition,
    robotRotation=tree.bodyRotation, robotJointAxis=tree.jointAxis);
equation
  massMatrix = motion.massMatrix;
  bias = motion.bias;
  actuatorEffort = motion.actuatorEffort;
  freeAcceleration = motion.freeAcceleration;
  bodyPosition = motion.bodyPosition;
  bodyRotation = motion.bodyRotation;
  jointAnchor = motion.jointAnchor;
  jointAxis = motion.jointAxis;
end MicroDuckInertiaMotionProbe;
