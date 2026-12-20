// SPDX-License-Identifier: Apache-2.0
package MicroDuckFiniteArena "Finite static geometry in the pinned Pollen benchmark"
  constant Integer polygonCount = 10829;
  constant Integer polygonVertexCount = 33858;

  record PolygonTopology "Packed convex mesh faces in the same mesh order as the plane hulls"
    Real meshFirstPolygon[11] = zeros(11);
    Real polygonFirstVertex[polygonCount + 1] = zeros(polygonCount + 1);
    Real polygonVertex[polygonVertexCount] = zeros(polygonVertexCount);
    Real polygonNormal[polygonCount, 3] = zeros(polygonCount, 3);
  end PolygonTopology;

  function contacts
    input Real vertices[:, 3];
    input Real edgeStart[size(vertices, 1) + 1];
    input Real neighbor[:];
    input Integer firstVertex[:];
    input Integer owner[size(firstVertex, 1)];
    input Real meshMount[size(firstVertex, 1), 3];
    input Real meshOrientation[size(firstVertex, 1), 4];
    input Real meshRadius[size(firstVertex, 1)];
    input Real bodyOrigin[:, 3];
    input Real bodyRotation[size(bodyOrigin, 1), 3, 3];
    input Real terrain[65, 65];
    input Integer capacity;
    input Boolean wallManifolds;
    input PolygonTopology topology;
    output Real point[capacity, 3];
    output Real normal[capacity, 3];
    output Real gap[capacity];
    output Integer contactBody[capacity];
    output Integer count;
  protected
    // geom 1 through 5 of the pinned Pollen arena, in discovery order.
    constant Real origin[5, 3] = [1.525, 0, 0.125; -1.525, 0, 0.125;
      0, 1.525, 0.125; 0, -1.525, 0.125; 0, 0, -0.003];
    constant Real lower[5, 3] = [-0.025, -1.55, -0.125; -0.025, -1.55, -0.125;
      -1.55, -0.025, -0.125; -1.55, -0.025, -0.125; -1.5, -1.5, -0.1];
    constant Real upper[5, 3] = [0.025, 1.55, 0.125; 0.025, 1.55, 0.125;
      1.55, 0.025, 0.125; 1.55, 0.025, 0.125; 1.5, 1.5, 0.0001];
    constant Integer hullCapacity = 1343;
    Real center[3];
    Real relative[3];
    Real radius;
    Real meshRotation[3, 3];
    Real hull[hullCapacity, 3];
    Real wallVertices[8, 3];
    Real witnessA[3];
    Real witnessB[3];
    Real axis[3];
    Real distance;
    Real boxFeature[3, 3];
    Real meshFeature[3, 3];
    Real wallPoints[4, 3];
    Real wallNormal[3];
    Real wallGaps[4];
    Integer wallCount;
    Real fieldPoint[capacity, 3];
    Real fieldNormal[capacity, 3];
    Real fieldGap[capacity];
    Integer fieldCount;
    Integer body;
    Integer lastVertex;
    Integer supportIndex;
    Real supportDepth;
    Real axisGap;
    Boolean separated;
    Boolean converged;
  algorithm
    point := zeros(capacity, 3);
    normal := zeros(capacity, 3);
    gap := zeros(capacity);
    contactBody := ones(capacity);
    count := 0;
    for geom in 1:5 loop
      for mesh in 1:size(firstVertex, 1) loop
        body := owner[mesh];
        center := bodyOrigin[body,:] + bodyRotation[body,:,:] * meshMount[mesh,:];
        relative := center - origin[geom,:];
        radius := meshRadius[mesh];
        if radius > 0 and Rumoca.Collision.aabbOverlap(relative - fill(radius, 3), relative + fill(radius, 3),
          lower[geom,:], upper[geom,:]) then
          meshRotation := bodyRotation[body,:,:] * Rumoca.LieGroups.SO3.Quat.to_DCM(meshOrientation[mesh,:]);
          lastVertex := if mesh < size(firstVertex, 1) then firstVertex[mesh + 1] - 1 else size(vertices, 1);
          assert(lastVertex >= firstVertex[mesh] and lastVertex - firstVertex[mesh] < hullCapacity,
            "Finite arena mesh must fit the hull buffer");
          separated := false;
          for component in 1:3 loop
            axisGap := max(relative[component] - upper[geom,component], lower[geom,component] - relative[component]);
            if axisGap > 0 then
              (supportIndex, supportDepth) := Rumoca.Collision.MeshPlane.supportVertex(vertices, edgeStart, neighbor,
                firstVertex[mesh], (if relative[component] > upper[geom,component] then -1 else 1) * meshRotation[component,:]);
              if axisGap > supportDepth then
                separated := true;
                break;
              end if;
            end if;
          end for;
          if not separated then
            for i in 1:hullCapacity loop
              hull[i,:] := relative + meshRotation * vertices[min(lastVertex, firstVertex[mesh] + i - 1),:];
            end for;
            if geom == 5 then
              (fieldPoint, fieldNormal, fieldGap, fieldCount, converged) := Rumoca.Collision.HeightField.contacts(
                hull, relative, terrain, {1.5, 1.5}, 0.0001, 0.1, capacity);
              assert(converged and count + fieldCount <= capacity, "Finite heightfield contact query exceeded its capacity");
              for i in 1:capacity loop
                if i > fieldCount then
                  break;
                end if;
                count := count + 1;
                point[count,:] := fieldPoint[i,:] + origin[geom,:];
                normal[count,:] := fieldNormal[i,:];
                gap[count] := fieldGap[i];
                contactBody[count] := body;
              end for;
            else
              wallVertices := Rumoca.Collision.ConvexPolytope.boxVertices(zeros(3), identity(3), upper[geom,:]);
              (distance, witnessA, witnessB, axis, converged, boxFeature, meshFeature) :=
                Rumoca.Collision.ConvexPolytope.signedDistanceWithFeatures(wallVertices, hull, -relative,
                  tolerance = 1e-10, maxIterations = 96, requireSeparationDistance = false);
              assert(converged, "Finite wall query did not converge");
              if distance < 0 then
                wallPoints := zeros(4, 3);
                wallPoints[1,:] := 0.5 * (witnessA + witnessB);
                wallNormal := -axis;
                wallGaps := zeros(4);
                wallGaps[1] := distance;
                wallCount := 1;
                if wallManifolds then
                  (wallPoints, wallNormal, wallGaps, wallCount) := clipWall(topology, mesh, meshRotation, wallVertices,
                    hull, boxFeature, meshFeature, witnessA, witnessB, wallNormal, distance);
                end if;
                assert(count + wallCount <= capacity, "Finite wall contact query exceeded its capacity");
                for i in 1:4 loop
                  if i > wallCount then
                    break;
                  end if;
                  count := count + 1;
                  point[count,:] := origin[geom,:] + wallPoints[i,:];
                  normal[count,:] := wallNormal;
                  gap[count] := wallGaps[i];
                  contactBody[count] := body;
                end for;
              end if;
            end if;
          end if;
        end if;
      end for;
    end for;
  end contacts;

protected
  function clipWall
    input PolygonTopology topology;
    input Integer mesh;
    input Real meshRotation[3, 3];
    input Real wallVertices[8, 3];
    input Real hull[:, 3];
    input Real wallFeature[3, 3];
    input Real hullFeature[3, 3];
    input Real witnessA[3];
    input Real witnessB[3];
    input Real penetrationNormal[3];
    input Real gap;
    output Real points[4, 3];
    output Real normal[3];
    output Real gaps[4];
    output Integer count;
  protected
    constant Integer maxFaces = 2432;
    constant Integer maxFaceVertices = 59;
    Integer faceVertices[maxFaces, maxFaceVertices];
    Integer faceSize[maxFaces];
    Real faceNormals[maxFaces, 3];
    Integer faceStart;
    Integer faceEnd;
    Integer polygon;
    Integer beginVertex;
  algorithm
    faceStart := integer(topology.meshFirstPolygon[mesh]);
    faceEnd := integer(topology.meshFirstPolygon[mesh + 1]);
    assert(faceStart >= 1 and faceEnd > faceStart and faceEnd <= polygonCount + 1 and faceEnd - faceStart <= maxFaces,
      "Finite wall mesh polygon range must fit the manifold buffer");
    faceVertices := fill(0, maxFaces, maxFaceVertices);
    faceSize := fill(0, maxFaces);
    faceNormals := zeros(maxFaces, 3);
    for i in 1:maxFaces loop
      polygon := faceStart + i - 1;
      if polygon >= faceEnd then
        break;
      end if;
      beginVertex := integer(topology.polygonFirstVertex[polygon]);
      faceSize[i] := integer(topology.polygonFirstVertex[polygon + 1]) - beginVertex;
      assert(faceSize[i] >= 3 and faceSize[i] <= maxFaceVertices, "Finite wall polygon must fit the manifold buffer");
      faceNormals[i,:] := meshRotation * topology.polygonNormal[polygon,:];
      for j in 1:maxFaceVertices loop
        if j > faceSize[i] then
          break;
        end if;
        faceVertices[i,j] := integer(topology.polygonVertex[beginVertex + j - 1]);
      end for;
    end for;
    (points, normal, gaps, count) := Rumoca.Collision.ConvexManifold.boxHullFromFeatures(
      wallVertices, identity(3), hull, faceVertices, faceSize, faceNormals,
      wallFeature, hullFeature, witnessA, witnessB, penetrationNormal, gap);
  end clipWall;
end MicroDuckFiniteArena;
