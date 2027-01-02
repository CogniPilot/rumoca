// SPDX-License-Identifier: Apache-2.0
within Rumoca.Collision;
package SolidConvexDeck "Broad and narrow phase for static convex deck pieces and articulated convex hulls "
  record Deck
    parameter Integer count(min=0)=0;
    parameter Real vertices[count,14,3]=zeros(count,14,3) "Deck-local convex vertices with repeated padding" annotation(Evaluate=false);
    parameter Real centers[count,3]=zeros(count,3) annotation(Evaluate=false);
    parameter Real boxes[count,6]=zeros(count,6) "Lower then upper corners, deck-local" annotation(Evaluate=false);
    parameter Real faceOffsets[count,9]=ones(count,9) "One-based polygon offsets with terminal entry" annotation(Evaluate=false);
    parameter Real faceVertex[count,28]=ones(count,28) "Exact one-based polygon vertex indices" annotation(Evaluate=false);
    parameter Real faceNormal[count,8,3]=zeros(count,8,3) "Outward unit polygon normals" annotation(Evaluate=false);
  end Deck;

  record Robot
    parameter Integer meshCount(min=0)=0;
    parameter Integer vertexCount(min=0)=0;
    parameter Integer faceCount(min=0)=0;
    parameter Integer indexCount(min=0)=0;
    parameter Real vertices[vertexCount,3]=zeros(vertexCount,3) "Convex hull vertices in their mesh frame" annotation(Evaluate=false);
    parameter Real boxes[meshCount,6]=zeros(meshCount,6) "Lower then upper corners in the mesh frame" annotation(Evaluate=false);
    parameter Real owners[meshCount]=ones(meshCount) "One-based articulated body indices" annotation(Evaluate=false);
    parameter Real mounts[meshCount,3]=zeros(meshCount,3) annotation(Evaluate=false);
    parameter Real orientations[meshCount,4]={{1,0,0,0} for i in 1:meshCount} annotation(Evaluate=false);
    parameter Real meshVertexFirst[meshCount+1]=ones(meshCount+1) annotation(Evaluate=false);
    parameter Real vertexFaceFirst[vertexCount+1]=ones(vertexCount+1) annotation(Evaluate=false);
    parameter Real vertexFace[indexCount]=ones(indexCount) annotation(Evaluate=false);
    parameter Real faceOffsets[faceCount+1]=ones(faceCount+1) annotation(Evaluate=false);
    parameter Real faceVertex[indexCount]=ones(indexCount) "One-based mesh-local indices in polygon order" annotation(Evaluate=false);
    parameter Real faceNormal[faceCount,3]=zeros(faceCount,3) annotation(Evaluate=false);
  end Robot;

  function contacts "Find and order the complete active convex contact set "
    input Deck deck;
    input Robot robot;
    input Real bodyOrigin[:,3];
    input Real bodyRotation[size(bodyOrigin,1),3,3];
    input Real deckOrigin[3];
    input Integer capacity;
    output Real point[capacity,3];
    output Real normal[capacity,3];
    output Real gap[capacity];
    output Integer owner[capacity];
    output Integer count;
    output Boolean complete;
  protected
    Integer meshCount=size(robot.owners,1);
    Real box[meshCount,6];
    Real center[meshCount,3];
    Real rotation[meshCount,3,3];
    Real pairPoints[4,3];
    Real pairNormal[3];
    Real pairGaps[4];
    Integer pairCount;
    Integer body;
    Real centerLocal[3];
    Real halfLocal[3];
    Real boxCenter[3];
    Real boxHalf[3];
    Boolean converged;
  algorithm
    point := zeros(capacity,3);
    normal := zeros(capacity,3);
    gap := zeros(capacity);
    owner := fill(1,capacity);
    count := 0;
    complete := true;
    for mesh in 1:meshCount loop
      body := integer(robot.owners[mesh]);
      assert(body >= 1 and body <= size(bodyOrigin,1),"Convex hull owner is outside the articulated tree ");
      center[mesh,:] := bodyOrigin[body,:] - deckOrigin + bodyRotation[body,:,:]*robot.mounts[mesh,:];
      rotation[mesh,:,:] := bodyRotation[body,:,:]*Rumoca.LieGroups.SO3.Quat.to_DCM(robot.orientations[mesh,:]);
      centerLocal := 0.5*(robot.boxes[mesh,4:6]+robot.boxes[mesh,1:3]);
      halfLocal := 0.5*(robot.boxes[mesh,4:6]-robot.boxes[mesh,1:3]);
      boxCenter := center[mesh,:]+rotation[mesh,:,:]*centerLocal;
      boxHalf := abs(rotation[mesh,:,:])*halfLocal+fill(1e-12,3);
      box[mesh,:] := cat(1,boxCenter-boxHalf,boxCenter+boxHalf);
    end for;
    // Match the static-geom then moving-geom discovery order.
    for solid in 1:size(deck.centers,1) loop
      for mesh in 1:meshCount loop
        if Rumoca.Collision.aabbOverlap(box[mesh,1:3],box[mesh,4:6],deck.boxes[solid,1:3],deck.boxes[solid,4:6]) then
          (pairPoints,pairNormal,pairGaps,pairCount,converged) := pairContacts(
            deck,solid,robot,mesh,center[mesh,:],rotation[mesh,:,:]);
          assert(converged,"Convex deck penetration query did not converge ");
          assert(count+pairCount <= capacity,"Convex deck contact capacity exhausted ");
          for i in 1:4 loop
            if i > pairCount then
              break;
            end if;
            count := count+1;
            point[count,:] := pairPoints[i,:]+deckOrigin;
            normal[count,:] := pairNormal;
            gap[count] := pairGaps[i];
            owner[count] := integer(robot.owners[mesh]);
          end for;
        end if;
      end for;
    end for;
  end contacts;

protected
  function pairContacts
    input Deck deck;
    input Integer solid;
    input Robot robot;
    input Integer mesh;
    input Real center[3];
    input Real rotation[3,3];
    output Real point[4,3];
    output Real normal[3];
    output Real gaps[4] "Signed gap of each contact";
    output Integer count;
    output Boolean converged;
  protected
    constant Integer hullCapacity=1343;
    Real gap;
    constant Integer faceCapacity=16;
    constant Integer polygonCapacity=59;
    Real hull[hullCapacity,3];
    Real board[14,3];
    Real witnessA[3];
    Real witnessB[3];
    Real axis[3];
    Real featureA[3,3];
    Real featureB[3,3];
    Integer firstVertex;
    Integer lastVertex;
    Integer localFirst;
    Integer offsetsB[faceCapacity+1];
    Integer indicesB[faceCapacity*polygonCapacity];
    Real normalsB[faceCapacity,3];
  algorithm
    point := zeros(4,3);
    normal := zeros(3);
    gaps := zeros(4);
    count := 0;
    firstVertex := integer(robot.meshVertexFirst[mesh]);
    lastVertex := integer(robot.meshVertexFirst[mesh+1])-1;
    assert(firstVertex >= 1 and lastVertex <= size(robot.vertices,1) and
      lastVertex >= firstVertex and lastVertex-firstVertex < hullCapacity,
      "Moving convex hull vertex range is outside the checked buffer ");
    for i in 1:hullCapacity loop
      hull[i,:] := center+rotation*robot.vertices[min(lastVertex,firstVertex+i-1),:];
    end for;
    board := deck.vertices[solid,:,:];
    (gap,witnessA,witnessB,axis,converged,featureA,featureB) :=
      ConvexPolytope.signedDistanceWithFeatures(board,hull,deck.centers[solid,:]-center,
        1e-10,96,requireSeparationDistance=false);
    if converged and gap < 0 then
      localFirst := 0;
      for i in 1:hullCapacity loop
        if max(abs(hull[i,:]-featureB[1,:])) == 0 then
          localFirst := i;
          break;
        end if;
      end for;
      assert(localFirst > 0 and firstVertex+localFirst-1 <= lastVertex,
        "Penetration support does not name a vertex in the moving hull ");
      (offsetsB,indicesB,normalsB) := incidentTopology(robot,firstVertex+localFirst-1,
        rotation,faceCapacity,polygonCapacity,lastVertex-firstVertex+1);
      (point,normal,gaps,count) := ConvexManifold.hullHullFromFeatures(
        board,{integer(deck.faceOffsets[solid,i]) for i in 1:9},
        {integer(deck.faceVertex[solid,i]) for i in 1:28},4,deck.faceNormal[solid,:,:],
        hull,offsetsB,indicesB,polygonCapacity,normalsB,featureA,featureB,witnessA,witnessB,-axis,gap);
    end if;
  end pairContacts;

  function incidentTopology "Gather only polygons incident to one support vertex "
    input Robot robot;
    input Integer vertex;
    input Real rotation[3,3];
    input Integer faceCapacity;
    input Integer polygonCapacity;
    input Integer hullVertexCount;
    output Integer offsets[faceCapacity+1];
    output Integer indices[faceCapacity*polygonCapacity];
    output Real normals[faceCapacity,3];
  protected
    Integer first=integer(robot.vertexFaceFirst[vertex]);
    Integer limit=integer(robot.vertexFaceFirst[vertex+1]);
    Integer used;
    Integer face;
    Integer beginVertex;
    Integer endVertex;
    Integer polygonSize;
    Integer localVertex;
  algorithm
    offsets := fill(1,faceCapacity+1);
    indices := ones(faceCapacity*polygonCapacity);
    normals := zeros(faceCapacity,3);
    used := 1;
    assert(first >= 1 and limit > first and limit <= size(robot.vertexFace,1)+1 and limit-first <= faceCapacity,
      "Convex vertex incidence range is outside the checked face buffer ");
    for i in 1:faceCapacity loop
      if first+i-1 < limit then
        face := integer(robot.vertexFace[first+i-1]);
        assert(face >= 1 and face <= size(robot.faceNormal,1),"Convex incidence names a missing polygon ");
        beginVertex := integer(robot.faceOffsets[face]);
        endVertex := integer(robot.faceOffsets[face+1]);
        polygonSize := endVertex-beginVertex;
        assert(beginVertex >= 1 and endVertex <= size(robot.faceVertex,1)+1 and
          polygonSize >= 3 and polygonSize <= polygonCapacity,"Convex polygon vertex range is outside the checked buffer ");
        normals[i,:] := rotation*robot.faceNormal[face,:];
        for j in 1:polygonCapacity loop
          if j > polygonSize then
            break;
          end if;
          localVertex := integer(robot.faceVertex[beginVertex+j-1]);
          assert(localVertex >= 1 and localVertex <= hullVertexCount,"Convex polygon names a vertex outside its hull ");
          indices[used] := localVertex;
          used := used+1;
        end for;
      end if;
      offsets[i+1] := used;
    end for;
  end incidentTopology;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Collision.SolidConvexDeck.contacts\">contacts</a> for a
moving collection of convex hulls over fixed convex pieces. The returned owner
identifies the body for each point. Reserve enough rows for all active pairs. Capacity
exhaustion and failed penetration queries trigger assertions before the function can
return a partial result.</p>
</html>"));
end SolidConvexDeck;
