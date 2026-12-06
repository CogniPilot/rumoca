// SPDX-License-Identifier: Apache-2.0
model MicroDuckControlIntervalProbe "Advance the arena with a fixed control over one to four physics steps"
  extends MicroDuckGroundGeometry;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  constant Real scaledTolerance = MicroDuckGroundStepProbe.scaledTolerance;
  constant Integer hinges = 14;
  constant Integer robotBodies = 15;
  constant Integer robotDofs = 20;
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

  input Integer substeps = 1;
  input Boolean useWarmStart = false;
  input Real warmAcceleration[dofs] = zeros(dofs);
  output Real acceleration[dofs];
  output Real positionNext[positions];
  output Real velocityNext[dofs];
  output Real force[rowCapacity];
  output Real convergence;
  output Real solverSteps[2];
protected
  function advanceInterval
    input Integer substeps;
    input Real mountPosition[hinges,3];
    input Real mountOrientation[hinges,4];
    input Real axis[hinges,3];
    input Real referencePosition[hinges];
    input Real armature[hinges];
    input Real mass[robotBodies];
    input Real centerOfMass[robotBodies,3];
    input Real principalAxes[robotBodies,4];
    input Real principalInertia[robotBodies,3];
    input Real gravity[3];
    input Real ballMass;
    input Real ballInertia[3];
    input Real ballPrincipalAxes[4];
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
    input Real vertices[vertexCount, 3];
    input Real edgeStart[vertexCount + 1];
    input Real neighbor[edgeCount];
    input Integer firstVertex[meshCount];
    input Integer bodyIndex[meshCount];
    input Real meshMount[meshCount, 3];
    input Real meshOrientation[meshCount, 4];
    input Real meshRadius[meshCount];
    input Real planeOrigin[3];
    input Real planeNormal[3];
    input Real margin;
    input Real ballRadius;
    input Real bodyInverseWeight[bodyCount];
    input Real dryFriction[dofs];
    input Real jointInverseWeight[dofs];
    input Real jointReference[dofs, 2];
    input Real jointImpedance[dofs, 5];
    input Real frictionImpedanceRatio;
    input Boolean useWarmStart;
    input Real warmAcceleration[dofs];
    output Real acceleration[dofs];
    output Real positionNext[positions];
    output Real velocityNext[dofs];
    output Real force[rowCapacity];
    output Real convergence;
    output Real solverSteps[2];
  protected
    Real massMatrix[dofs,dofs];
    Real bias[dofs];
    Real actuatorEffort[dofs];
    Real freeAcceleration[dofs];
    Real bodyPosition[bodies,3];
    Real bodyRotation[bodies,3,3];
    Real jointAnchor[bodies-1,3];
    Real jointAxis[bodies-1,3];
    Real mount[hinges,3,3];
    Real spatialInertia[robotBodies,6,6];
    Real ballAxes[3,3];
    Real ballTensor[3,3];
  algorithm
    assert(substeps >= 1 and substeps <= 4, "Expected one to four 5 ms physics steps");
    (mount, spatialInertia) := MicroDuckTreeProbe.bodyGeometry(
      mountOrientation, mass, centerOfMass, principalAxes, principalInertia);
    ballAxes := Quat.to_DCM(ballPrincipalAxes);
    ballTensor := ballAxes * diagonal(ballInertia) * transpose(ballAxes);
    positionNext := position;
    velocityNext := velocity;
    acceleration := warmAcceleration;
    force := zeros(rowCapacity);
    convergence := 0;
    solverSteps := zeros(2);
    for substep in 1:4 loop
      if substep > substeps then
        break;
      end if;
      (massMatrix, bias, actuatorEffort, freeAcceleration, bodyPosition, bodyRotation, jointAnchor, jointAxis) :=
        MicroDuckInertiaMotionProbe.arenaMotion(mountPosition, mount, axis, referencePosition, armature, spatialInertia,
          gravity, ballMass, ballTensor, positionNext, velocityNext, damping, nonServoEffort, control,
          servoDof, servoGear, servoGain, servoBias, servoControlRange, servoForceRange);
      (acceleration, positionNext, velocityNext, force, convergence, solverSteps) :=
        MicroDuckGroundStepProbe.advance(vertices, edgeStart, neighbor, firstVertex, bodyIndex,
          meshMount, meshOrientation, meshRadius, planeOrigin, planeNormal, margin, ballRadius,
          bodyPosition, bodyRotation, bodyInverseWeight, jointAnchor, jointAxis, velocityNext,
          dryFriction, jointInverseWeight, jointReference, jointImpedance, frictionImpedanceRatio,
          massMatrix, freeAcceleration, positionNext, damping,
          if useWarmStart then acceleration else freeAcceleration);
      assert(convergence > 0.5, "Constraint solver did not converge inside the policy interval");
    end for;
  end advanceInterval;
equation
  (acceleration, positionNext, velocityNext, force, convergence, solverSteps) =
    advanceInterval(
      substeps, mountPosition, mountOrientation, axis, referencePosition, armature, mass,
      centerOfMass, principalAxes, principalInertia, gravity, ballMass, ballInertia,
      ballPrincipalAxes, position, velocity, damping, nonServoEffort, control, servoDof,
      servoGear, servoGain, servoBias, servoControlRange, servoForceRange, vertices, edgeStart,
      neighbor, firstVertex, bodyIndex, meshMount, meshOrientation, meshRadius, planeOrigin,
      planeNormal, margin, ballRadius, bodyInverseWeight, dryFriction, jointInverseWeight,
      jointReference, jointImpedance, frictionImpedanceRatio, useWarmStart, warmAcceleration);
end MicroDuckControlIntervalProbe;
