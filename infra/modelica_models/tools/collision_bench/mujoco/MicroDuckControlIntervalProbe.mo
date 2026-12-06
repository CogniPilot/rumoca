// SPDX-License-Identifier: Apache-2.0
model MicroDuckControlIntervalProbe "Advance the arena with a fixed control over one to four physics steps"
  extends MicroDuckIntervalDynamics;
  input Real position[positions] = cat(1, {0,0,0,1}, zeros(20), {1,0,0,0});
  input Real velocity[dofs] = zeros(dofs);

  input Integer substeps = 1;
  input Boolean useWarmStart = false;
  input Real warmAcceleration[dofs] = zeros(dofs);
  output Real acceleration[dofs];
  output Real positionNext[positions];
  output Real velocityNext[dofs];
  output Real force[rowCapacity];
  output Real convergence;
  output Real solverSteps[2];
  output Real contactCounts[2] "Last substep's contact point and constraint row counts";
equation
  (acceleration, positionNext, velocityNext, force, convergence, solverSteps, contactCounts) =
    advanceInterval(
      substeps, mountPosition, mountOrientation, axis, referencePosition, armature, mass,
      centerOfMass, principalAxes, principalInertia, gravity, ballMass, ballInertia,
      ballPrincipalAxes, position, velocity, damping, nonServoEffort, control, servoDof,
      servoGear, servoGain, servoBias, servoControlRange, servoForceRange, vertices, edgeStart,
      neighbor, firstVertex, bodyIndex, meshMount, meshOrientation, meshRadius, planeOrigin,
      planeNormal, margin, ballRadius, bodyInverseWeight, dryFriction, jointInverseWeight,
      jointReference, jointImpedance, frictionImpedanceRatio, useWarmStart, warmAcceleration,
      finiteArena, terrain, wallManifolds, wallTopology);
end MicroDuckControlIntervalProbe;
