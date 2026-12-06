// SPDX-License-Identifier: Apache-2.0
model MicroDuckFreeMotionProbe "Apply actuator and inertial forces before contact"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  constant Integer hinges = 14;
  constant Integer robotBodies = 15;
  constant Integer robotDofs = 20;
  constant Integer dofs = 26;
  constant Integer positions = 28;
  constant Integer bodies = 17;

  input Real robotMassMatrix[robotDofs,robotDofs] = identity(robotDofs);
  input Real robotBias[robotDofs] = zeros(robotDofs);
  input Real robotPosition[robotBodies,3] = zeros(robotBodies,3);
  input Real robotRotation[robotBodies,3,3] = {identity(3) for i in 1:robotBodies};
  input Real robotJointAxis[hinges,3] = zeros(hinges,3);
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

  function freeMotion
    input Real robotMassMatrix[robotDofs,robotDofs];
    input Real robotBias[robotDofs];
    input Real robotPosition[robotBodies,3];
    input Real robotRotation[robotBodies,3,3];
    input Real robotJointAxis[hinges,3];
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
    Real netEffort[dofs];
  algorithm
    massMatrix := [robotMassMatrix, zeros(robotDofs,6);
      zeros(3,robotDofs), ballMass * identity(3), zeros(3,3);
      zeros(3,robotDofs), zeros(3,3), ballTensor];
    bias := cat(1, robotBias, -ballMass * gravity, cross(velocity[24:26], ballTensor * velocity[24:26]));
    actuatorEffort := servoEffort(position, velocity, control, servoDof, servoGear, servoGain,
      servoBias, servoControlRange, servoForceRange);
    netEffort := actuatorEffort + nonServoEffort - damping .* velocity - bias;
    freeAcceleration := cat(1, inverseInertia(robotMassMatrix, netEffort[1:robotDofs]),
      netEffort[21:23] / ballMass, inverseInertia(ballTensor, netEffort[24:26]));

    bodyPosition[1,:] := zeros(3);
    bodyPosition[2:16,:] := robotPosition;
    bodyPosition[17,:] := position[22:24];
    bodyRotation[1,:,:] := identity(3);
    for body in 1:robotBodies, row in 1:3, column in 1:3 loop
      bodyRotation[body + 1,row,column] := robotRotation[body,row,column];
    end for;
    bodyRotation[17,:,:] := Quat.to_DCM(position[25:28]);
    jointAnchor := bodyPosition[2:17,:];
    jointAxis[1,:] := zeros(3);
    jointAxis[2:15,:] := robotJointAxis;
    jointAxis[16,:] := zeros(3);
  end freeMotion;
protected
  function servoEffort
    input Real position[:];
    input Real velocity[:];
    input Real control[:];
    input Integer servoDof[size(control,1)];
    input Real gear[size(control,1)];
    input Real gain[size(control,1)];
    input Real bias[size(control,1),3];
    input Real controlRange[size(control,1),2];
    input Real forceRange[size(control,1),2];
    output Real effort[size(velocity,1)];
  protected
    Integer dof;
    Real demand;
    Real shaftForce;
  algorithm
    effort := zeros(size(velocity,1));
    for i in 1:size(control,1) loop
      dof := servoDof[i];
      demand := max(controlRange[i,1], min(controlRange[i,2], control[i]));
      shaftForce := gain[i] * demand + bias[i,1] +
        gear[i] * (bias[i,2] * position[dof + 1] + bias[i,3] * velocity[dof]);
      effort[dof] := effort[dof] + gear[i] * max(forceRange[i,1], min(forceRange[i,2], shaftForce));
    end for;
  end servoEffort;

  function inverseInertia
    input Real mass[:,size(mass,1)];
    input Real force[size(mass,1)];
    output Real acceleration[size(mass,1)];
  protected
    Real rhs[size(mass,1),1];
    Real result[size(mass,1),1];
    Boolean solved;
  algorithm
    rhs := zeros(size(mass,1),1);
    rhs[:,1] := force;
    (result, solved) := Rumoca.LinearAlgebra.solveSPD(mass, rhs);
    assert(solved, "Free acceleration requires positive-definite generalized inertia");
    acceleration := result[:,1];
  end inverseInertia;

  Real ballAxes[3,3];
equation
  ballAxes = Quat.to_DCM(ballPrincipalAxes);
  (massMatrix, bias, actuatorEffort, freeAcceleration, bodyPosition, bodyRotation, jointAnchor, jointAxis) =
    freeMotion(robotMassMatrix, robotBias, robotPosition, robotRotation, robotJointAxis, gravity,
      ballMass, ballAxes * diagonal(ballInertia) * transpose(ballAxes), position, velocity, damping,
      nonServoEffort, control, servoDof, servoGear, servoGain, servoBias, servoControlRange, servoForceRange);
end MicroDuckFreeMotionProbe;
