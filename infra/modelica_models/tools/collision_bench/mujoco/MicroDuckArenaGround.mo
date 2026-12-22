// SPDX-License-Identifier: Apache-2.0
partial model MicroDuckArenaGround
  extends MicroDuckGroundGeometry;
  input Real bodyOrigin[bodyCount, 3] = zeros(bodyCount, 3);
  input Real bodyRotation[bodyCount, 3, 3] = {identity(3) for i in 1:bodyCount};
  input Real velocity[dofs] = zeros(dofs);
  input Real jointAnchor[bodyCount - 1, 3] = zeros(bodyCount - 1, 3);
  input Real jointAxis[bodyCount - 1, 3] = {{0,0,1} for i in 1:bodyCount - 1};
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
    input Boolean finiteArena = false;
    input Real terrain[65, 65] = zeros(65, 65);
    input Boolean wallManifolds = false;
    input MicroDuckFiniteArena.PolygonTopology topology = MicroDuckFiniteArena.PolygonTopology();
    input Boolean boardwalk = false;
    input Real boardwalkOrigin[3] = zeros(3);
    output Real jacobian[rowCapacity, dofs];
    output Real reference[rowCapacity];
    output Real regularization[rowCapacity];
    output Real frictionLimit[rowCapacity];
    output Real contactCounts[2] "Number of contact points and active constraint rows";
  protected
    Real meshCountAtPlane[meshCount];
    Real meshPoint[meshCount, 3, 3];
    Real meshGap[meshCount, 3];
    Real basis[3, 3];
    Real contactBasis[contactSlots, 3, 3];
    Real finitePoint[contactSlots, 3];
    Real finiteNormal[contactSlots, 3];
    Real finiteGap[contactSlots];
    Integer finiteBody[contactSlots];
    Integer finiteCount;
    Boolean complete;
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
    basis := Rumoca.Collision.MeshPlane.contactFrame(planeNormal);
    contactBasis := {basis for i in 1:contactSlots};
    count := 0;
    pair := fill(1, contactSlots, 2);
    dimension := fill(3, contactSlots);
    point := zeros(contactSlots, 3);
    gap := zeros(contactSlots);
    friction := {{1,1,0.005,0.0001,0.0001} for i in 1:contactSlots};
    solverReference := {{0.02,1} for i in 1:contactSlots};
    if not boardwalk then
      (meshPoint, meshGap, meshCountAtPlane) := Rumoca.Collision.MeshPlane.contactBatch(
        vertices, edgeStart, neighbor, firstVertex, owner, meshMount, meshOrientation,
        meshRadius, bodyOrigin, bodyRotation, planeOrigin, planeNormal, margin);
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
      ball := Rumoca.Collision.planeSphere(planeOrigin, planeNormal, bodyOrigin[bodyCount,:], zeros(3), ballRadius);
      ballPoint := 0.5 * (ball.armB + bodyOrigin[bodyCount,:] + ball.armA);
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
    end if;
    if finiteArena or boardwalk then
      if boardwalk then
        (finitePoint, finiteNormal, finiteGap, finiteBody, finiteCount, complete) := boardwalkContacts(
          vertices, edgeStart, neighbor, firstVertex, owner, meshMount, meshOrientation, meshRadius,
          bodyOrigin, bodyRotation, boardwalkOrigin, margin);
        assert(complete, "Boardwalk contact capacity exceeded");
      else
        (finitePoint, finiteNormal, finiteGap, finiteBody, finiteCount) := MicroDuckFiniteArena.contacts(
          vertices, edgeStart, neighbor, firstVertex, owner, meshMount, meshOrientation, meshRadius,
          bodyOrigin, bodyRotation, terrain, contactSlots, wallManifolds, topology);
      end if;
      assert(count + finiteCount <= contactSlots, "Arena contact capacity exceeded");
      for i in 1:contactSlots loop
        if i > finiteCount then
          break;
        end if;
        count := count + 1;
        pair[count,2] := finiteBody[i];
        point[count,:] := finitePoint[i,:];
        contactBasis[count,:,:] := Rumoca.Collision.MeshPlane.contactFrame(finiteNormal[i,:]);
        gap[count] := finiteGap[i];
      end for;
    end if;
    (jacobian, reference, regularization, frictionLimit, rowCount) := Rumoca.Collision.PyramidalContact.assemble(
      rowCapacity, parent, firstDof, dofCount, joint, bodyOrigin, bodyRotation, bodyInverseWeight,
      jointAnchor, jointAxis, velocity, dryFriction, jointInverseWeight, jointReference, jointImpedance,
      count, pair, dimension, point, contactBasis, friction, gap,
      solverReference, {{0.9,0.95,0.001,0.5,2} for i in 1:contactSlots}, frictionImpedanceRatio, 0.005);
    contactCounts := {count, rowCount};
  end contactSystem;

  function boardwalkContacts
    import Deck = RumPakStd.Worlds.Outdoor.Ocean.Boardwalk;
    input Real vertices[vertexCount,3];
    input Real edgeStart[vertexCount+1];
    input Real neighbor[edgeCount];
    input Integer firstVertex[meshCount];
    input Integer owner[meshCount];
    input Real meshMount[meshCount,3];
    input Real meshOrientation[meshCount,4];
    input Real meshRadius[meshCount];
    input Real bodyOrigin[bodyCount,3];
    input Real bodyRotation[bodyCount,3,3];
    input Real origin[3];
    input Real margin;
    output Real point[contactSlots,3];
    output Real normal[contactSlots,3];
    output Real gap[contactSlots];
    output Integer body[contactSlots];
    output Integer count;
    output Boolean complete;
  algorithm
    (point, normal, gap, body, count, complete) := Rumoca.Collision.TriangulatedDeck.contacts(
      vertices, edgeStart, neighbor, firstVertex, owner, meshMount, meshOrientation, meshRadius,
      bodyOrigin, bodyRotation, Deck.facets, origin, Deck.gridMinimum, Deck.cellSize, Deck.cells,
      Deck.cellFirst, Deck.cellFacets, Deck.heightRange, Deck.maximumHorizontalNormal, margin, contactSlots);
  end boardwalkContacts;
end MicroDuckArenaGround;
