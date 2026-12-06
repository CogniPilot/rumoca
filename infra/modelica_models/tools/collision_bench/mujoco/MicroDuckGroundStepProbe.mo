// SPDX-License-Identifier: Apache-2.0
model MicroDuckGroundStepProbe "Generate contacts, solve constrained motion and integrate one arena step"
  extends MicroDuckArenaGround;
  import Integration = Rumoca.MultiBodyLie.Integration;
  constant Integer positions = 28;
  constant Real scaledTolerance = 1e-13;
  constant Real step(unit = "s") = 0.005;
  input Real position[positions] = cat(1, {0, 0, 0, 1}, zeros(20), {1, 0, 0, 0});
  input Real damping[dofs] = zeros(dofs);
  input Real massMatrix[dofs, dofs] = identity(dofs);
  input Real freeAcceleration[dofs] = zeros(dofs);
  input Boolean useWarmStart = false;
  input Real warmAcceleration[dofs] = zeros(dofs);
  output Real acceleration[dofs];
  output Real positionNext[positions];
  output Real velocityNext[dofs];
  output Real force[rowCapacity];
  output Real convergence;
  output Real solverSteps[2];

  function advance
    input Real vertices[vertexCount, 3];
    input Real edgeStart[vertexCount + 1];
    input Real neighbor[edgeCount];
    input Integer firstVertex[meshCount];
    input Integer owner[meshCount];
    input Real meshMount[meshCount, 3];
    input Real meshOrientation[meshCount, 4];
    input Real meshRadius[meshCount];
    input Real planeOrigin[3];
    input Real planeNormal[3];
    input Real margin;
    input Real ballRadius;
    input Real bodyOrigin[bodyCount, 3];
    input Real bodyRotation[bodyCount, 3, 3];
    input Real bodyInverseWeight[bodyCount];
    input Real jointAnchor[bodyCount - 1, 3];
    input Real jointAxis[bodyCount - 1, 3];
    input Real velocity[dofs];
    input Real dryFriction[dofs];
    input Real jointInverseWeight[dofs];
    input Real jointReference[dofs, 2];
    input Real jointImpedance[dofs, 5];
    input Real frictionImpedanceRatio;
    input Real mass[dofs, dofs];
    input Real free[dofs];
    input Real position[positions];
    input Real damping[dofs];
    input Real warmAcceleration[dofs];
    input Boolean finiteArena = false;
    input Real terrain[65, 65] = zeros(65, 65);
    input Boolean wallManifolds = false;
    input MicroDuckFiniteArena.PolygonTopology topology = MicroDuckFiniteArena.PolygonTopology();
    input Boolean boardwalk = false;
    input Real boardwalkOrigin[3] = zeros(3);
    output Real acceleration[dofs];
    output Real positionNext[positions];
    output Real velocityNext[dofs];
    output Real force[rowCapacity];
    output Real convergence;
    output Real solverSteps[2];
    output Real contactCounts[2];
  protected
    Real jacobian[rowCapacity, dofs];
    Real reference[rowCapacity];
    Real regularization[rowCapacity];
    Real frictionLimit[rowCapacity];
  algorithm
    (jacobian, reference, regularization, frictionLimit, contactCounts) := contactSystem(
      vertices, edgeStart, neighbor, firstVertex, owner, meshMount, meshOrientation,
      meshRadius, planeOrigin, planeNormal, margin, ballRadius, bodyOrigin, bodyRotation,
      bodyInverseWeight, jointAnchor, jointAxis, velocity, dryFriction, jointInverseWeight,
      jointReference, jointImpedance, frictionImpedanceRatio, finiteArena, terrain, wallManifolds, topology,
      boardwalk, boardwalkOrigin);
    (acceleration, force, convergence, solverSteps) := ArticulatedContactProbe.solveRows(mass,
      jacobian, regularization, reference, free, frictionLimit, warmAcceleration, scaledTolerance);
    velocityNext := Integration.dampedVelocity(mass, velocity, mass * acceleration, damping, step);
    // Robot free joint, 14 hinges, then the ball's free joint.
    positionNext[1:3] := position[1:3] + step * velocityNext[1:3];
    positionNext[4:7] := Integration.bodyAngularStep(position[4:7], velocityNext[4:6], step);
    positionNext[8:24] := position[8:24] + step * velocityNext[7:23];
    positionNext[25:28] := Integration.bodyAngularStep(position[25:28], velocityNext[24:26], step);
  end advance;
equation
  (acceleration, positionNext, velocityNext, force, convergence, solverSteps) =
    advance(vertices, edgeStart, neighbor, firstVertex, bodyIndex,
      meshMount, meshOrientation, meshRadius, planeOrigin, planeNormal, margin, ballRadius,
      bodyOrigin, bodyRotation, bodyInverseWeight, jointAnchor, jointAxis, velocity,
      dryFriction, jointInverseWeight, jointReference, jointImpedance, frictionImpedanceRatio,
      massMatrix, freeAcceleration, position, damping,
      if useWarmStart then warmAcceleration else freeAcceleration);
end MicroDuckGroundStepProbe;
