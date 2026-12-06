// SPDX-License-Identifier: Apache-2.0
partial model MicroDuckArenaGround "Pollen arena geometry and grounded contact law shared by the benchmark fixtures"
  constant Integer meshCount = 10;
  constant Integer bodyCount = 17;
  constant Integer vertexCount = 6160;
  constant Integer edgeCount = 36840;
  input Real vertices[vertexCount, 3] = zeros(vertexCount, 3);
  input Real edgeStart[vertexCount + 1] = fill(1.0, vertexCount + 1);
  input Real neighbor[edgeCount] = fill(1.0, edgeCount);
  input Integer firstVertex[meshCount] = fill(1, meshCount);
  input Integer bodyIndex[meshCount] = fill(1, meshCount);
  input Real meshMount[meshCount, 3] = zeros(meshCount, 3);
  input Real meshOrientation[meshCount, 4] = {{1, 0, 0, 0} for i in 1:meshCount};
  input Real meshRadius[meshCount] = zeros(meshCount);
  input Real bodyOrigin[bodyCount, 3] = zeros(bodyCount, 3);
  input Real bodyRotation[bodyCount, 3, 3] = {identity(3) for i in 1:bodyCount};
  input Real planeOrigin[3] = {0,0,-1};
  input Real planeNormal[3] = {0, 0, 1};
  input Real margin = 0;
  input Real ballRadius = 0.05;
  constant Integer dofs = 26;
  constant Integer contactSlots = 7;
  constant Integer rowCapacity = 48;
  input Real velocity[dofs] = zeros(dofs);
  input Real bodyInverseWeight[bodyCount] = ones(bodyCount);
  input Real jointAnchor[bodyCount - 1, 3] = zeros(bodyCount - 1, 3);
  input Real jointAxis[bodyCount - 1, 3] = {{0,0,1} for i in 1:bodyCount - 1};
  input Real dryFriction[dofs] = zeros(dofs);
  input Real jointInverseWeight[dofs] = ones(dofs);
  input Real jointReference[dofs, 2] = {{0.02,1} for i in 1:dofs};
  input Real jointImpedance[dofs, 5] = {{0.9,0.95,0.001,0.5,2} for i in 1:dofs};
  input Real frictionImpedanceRatio = 1;
protected
  function contactSystem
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
    output Real jacobian[rowCapacity, dofs];
    output Real reference[rowCapacity];
    output Real regularization[rowCapacity];
    output Real frictionLimit[rowCapacity];
  protected
    Real meshCountAtPlane[meshCount];
    Real meshPoint[meshCount, 3, 3];
    Real meshGap[meshCount, 3];
    Real basis[3, 3];
    Real ballPoint[3];
    Rumoca.Collision.ContactPoint ball;
    constant Integer parent[bodyCount] = MicroDuckContactRowsProbe.parent;
    constant Integer firstDof[bodyCount] = MicroDuckContactRowsProbe.firstDof;
    constant Integer dofCount[bodyCount] = MicroDuckContactRowsProbe.dofCount;
    constant Integer joint[bodyCount] = {i - 1 for i in 1:bodyCount};
    Integer count;
    Integer pair[contactSlots, 2];
    Integer dimension[contactSlots];
    Real point[contactSlots, 3];
    Real gap[contactSlots];
    Real friction[contactSlots, 5];
    Real solverReference[contactSlots, 2];
    Real rowCount;
  algorithm
    (meshPoint, meshGap, meshCountAtPlane) := Rumoca.Collision.MeshPlane.contactBatch(
      vertices, edgeStart, neighbor, firstVertex, owner, meshMount, meshOrientation,
      meshRadius, bodyOrigin, bodyRotation, planeOrigin, planeNormal, margin);
    basis := Rumoca.Collision.MeshPlane.contactFrame(planeNormal);
    ball := Rumoca.Collision.planeSphere(planeOrigin, planeNormal, bodyOrigin[bodyCount,:], zeros(3), ballRadius);
    ballPoint := 0.5 * (ball.armB + bodyOrigin[bodyCount,:] + ball.armA);
    count := 0;
    pair := fill(1, contactSlots, 2);
    dimension := fill(3, contactSlots);
    point := zeros(contactSlots, 3);
    gap := zeros(contactSlots);
    friction := {{1,1,0.005,0.0001,0.0001} for i in 1:contactSlots};
    solverReference := {{0.02,1} for i in 1:contactSlots};
    for mesh in 1:meshCount loop
      for witness in 1:3 loop
        if witness <= meshCountAtPlane[mesh] then
          count := count + 1;
          assert(count <= contactSlots, "Arena contact capacity exceeded");
          pair[count, 2] := owner[mesh];
          point[count, :] := meshPoint[mesh, witness, :];
          gap[count] := meshGap[mesh, witness];
        end if;
      end for;
    end for;
    if ball.gap < 0 then
      count := count + 1;
      assert(count <= contactSlots, "Arena contact capacity exceeded");
      pair[count, 2] := bodyCount;
      dimension[count] := 6;
      point[count, :] := ballPoint;
      gap[count] := ball.gap;
      friction[count, :] := {1,1,0.01,0.003,0.003};
      solverReference[count, :] := {0.025,0.7};
    end if;
    (jacobian, reference, regularization, frictionLimit, rowCount) := Rumoca.Collision.PyramidalContact.assemble(
      rowCapacity, parent, firstDof, dofCount, joint, bodyOrigin, bodyRotation, bodyInverseWeight,
      jointAnchor, jointAxis, velocity, dryFriction, jointInverseWeight, jointReference, jointImpedance,
      count, pair, dimension, point, {basis for i in 1:contactSlots}, friction, gap,
      solverReference, {{0.9,0.95,0.001,0.5,2} for i in 1:contactSlots}, frictionImpedanceRatio, 0.005);
  end contactSystem;
end MicroDuckArenaGround;
