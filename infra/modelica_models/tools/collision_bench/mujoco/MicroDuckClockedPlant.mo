// SPDX-License-Identifier: Apache-2.0
model MicroDuckClockedPlant "Arena plant owning its integrated state and Newton warm start"
  extends MicroDuckIntervalDynamics;
  parameter Integer physicsStepsPerTick(min=1,max=4)=4;
  parameter Real initialPosition[positions] = cat(1, {0,0,0,1}, zeros(20), {1,0,0,0});
  parameter Real initialVelocity[dofs] = zeros(dofs);
  parameter Real initialAcceleration[dofs] = zeros(dofs);
  input Boolean useWarmStart = true;
  output Real positionNext[positions];
  output Real velocityNext[dofs];
  output Real acceleration[dofs];
  discrete output Real force[rowCapacity](each start=0,each fixed=true);
  discrete output Real convergence(start=1,fixed=true);
  discrete output Real solverSteps[2](each start=0,each fixed=true);
protected
  // The first sampled update starts from the FMI instance parameters.
  discrete Boolean stepped(start=false,fixed=true);
  discrete Real q[positions](each start=0,each fixed=true);
  discrete Real v[dofs](each start=0,each fixed=true);
  discrete Real a[dofs](each start=0,each fixed=true);
  final parameter Real period(unit="s") = physicsStepsPerTick * MicroDuckGroundStepProbe.step;
equation
  positionNext = if stepped then q else initialPosition;
  velocityNext = if stepped then v else initialVelocity;
  acceleration = if stepped then a else initialAcceleration;
  when sample(period, period) then
    stepped = true;
    (a, q, v, force, convergence, solverSteps) =
      advanceInterval(
        physicsStepsPerTick, mountPosition, mountOrientation, axis, referencePosition, armature, mass,
        centerOfMass, principalAxes, principalInertia, gravity, ballMass, ballInertia,
        ballPrincipalAxes, if pre(stepped) then pre(q) else initialPosition,
        if pre(stepped) then pre(v) else initialVelocity, damping, nonServoEffort, control, servoDof,
        servoGear, servoGain, servoBias, servoControlRange, servoForceRange, vertices, edgeStart,
        neighbor, firstVertex, bodyIndex, meshMount, meshOrientation, meshRadius, planeOrigin,
        planeNormal, margin, ballRadius, bodyInverseWeight, dryFriction, jointInverseWeight,
        jointReference, jointImpedance, frictionImpedanceRatio, useWarmStart,
        if pre(stepped) then pre(a) else initialAcceleration, finiteArena, terrain, wallManifolds, wallTopology,
        boardwalk, boardwalkOrigin);
  end when;
end MicroDuckClockedPlant;
