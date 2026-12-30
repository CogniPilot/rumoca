// SPDX-License-Identifier: Apache-2.0
// Mesh manifold and frame adapted from MuJoCo Warp 3.8.1, collision_gjk.py and collision_convex.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model PollenManifold "Feature matching and common-depth contact points for Pollen"
  import C = Agibot089ConvexSupport;
  import M = Agibot089ConvexManifold;

  function aligned
    input Real left[:,4], right[size(left,1),4];
    output Integer indices[2];
  algorithm
    indices := {0,0};
    for i in 1:size(left,1)-1 loop
      if i > left[size(left,1),1] then
        break;
      end if;
      for j in 1:size(left,1)-1 loop
        if j > right[size(right,1),1] then
          break;
        end if;
        if C.projection(left[i,1:3],right[j,1:3]) < -cos(0.0016) then
          indices := {i,j};
          return;
        end if;
      end for;
    end for;
  end aligned;

  function perpendicular
    input Real candidates[:,6], face[size(candidates,1),4];
    output Integer indices[2];
  algorithm
    indices := {0,0};
    for i in 1:size(candidates,1)-1 loop
      if i > face[size(candidates,1),1] then
        break;
      end if;
      for j in 1:size(candidates,1)-1 loop
        if j > candidates[size(candidates,1),4] then
          break;
        end if;
        if abs(C.projection(candidates[j,1:3],face[i,1:3])) < sin(0.0016) then
          indices := {j,i};
          return;
        end if;
      end for;
    end for;
  end perpendicular;

  function clip "Sutherland-Hodgman with the pinned edge traversal and no margin pruning"
    input Real reference[:,3], incident[size(reference,1),3], plane[3], direction[3];
    output Real points[5,6] "Left and right witness, followed by count in final row";
  protected
    Integer nref, n, j, count, selected[4];
    Real polygon[2*size(reference,1),3], next[2*size(reference,1),3], boundary[4], state[5];
  algorithm
    points := zeros(5,6);
    nref := integer(reference[size(reference,1),1]);
    n := integer(incident[size(reference,1),1]);
    polygon := zeros(2*size(reference,1),3);
    next := zeros(2*size(reference,1),3);
    polygon[1:size(reference,1)-1,:] := incident[1:size(reference,1)-1,:];
    for edge in 1:size(reference,1)-1 loop
      if edge > nref then
        break;
      end if;
      j := if edge == nref then 1 else edge+1;
      boundary := C.clipPlane(reference[edge,:],reference[j,:],plane);
      count := 0;
      for i in 1:2*size(reference,1) loop
        if i > n then
          break;
        end if;
        j := if i == n then 1 else i+1;
        state := C.clipEdge(reference[edge,:],boundary[1:3],polygon[i,:],polygon[j,:],boundary[4]);
        if state[4] <> 0 then
          count := count+1;
          assert(count <= 2*size(reference,1), "Convex clipping overflow");
          next[count,:] := state[1:3];
        end if;
        if state[5] <> 0 then
          count := count+1;
          assert(count <= 2*size(reference,1), "Convex clipping overflow");
          next[count,:] := polygon[j,:];
        end if;
      end for;
      polygon := next;
      n := count;
    end for;
    selected := {1,2,3,4};
    if n > 4 then
      selected := M.reduceQuad(polygon,n,true);
      n := 4;
    end if;
    for i in 1:4 loop
      if i <= n then
        points[i,4:6] := polygon[selected[i],:];
        points[i,1:3] := points[i,4:6]-direction;
      end if;
    end for;
    points[5,1] := n;
  end clip;

  function manifold
    input Real penetration[33], posA[3], posB[3], rotA[3,3], rotB[3,3], a[:,3], b[:,3];
    input Real normalA[:,3], normalB[:,3];
    input Integer incidenceA[:,:], incidenceB[size(incidenceA,1),size(incidenceA,2)];
    input Integer polygonA[:,:], polygonB[size(polygonA,1),size(polygonA,2)];
    input Integer kindA = 7;
    output Real witnesses[5,6];
  protected
    Integer idsA[4], idsB[4], pair[2], i, j;
    Real direction[3], distance;
    Real left[min(size(incidenceA,1),size(incidenceA,2)),4], right[size(left,1),4], edges[size(left,1),6];
    Real faceA[min(size(polygonA,1),size(polygonA,2)),3], faceB[size(faceA,1),3];
  algorithm
    witnesses := zeros(5,6);
    witnesses[1,:] := penetration[2:7];
    witnesses[5,1] := 1;
    direction := penetration[5:7]-penetration[2:4];
    distance := sqrt(C.projection(direction,direction));
    idsA := M.feature(penetration,1);
    idsB := M.feature(penetration,2);
    left := M.normals(kindA,idsA,rotA,-direction,normalA,incidenceA);
    right := M.normals(7,idsB,rotB,direction,normalB,incidenceB);
    pair := aligned(left,right);
    if pair[1] <> 0 then
      i := pair[1];
      j := pair[2];
      faceA := M.recoverFace(kindA,integer(left[i,4]),rotA,posA,a[1,:],a,polygonA,false);
      faceB := M.recoverFace(7,integer(right[j,4]),rotB,posB,zeros(3),b,polygonB,false);
      witnesses := clip(faceA,faceB,left[i,1:3],distance*right[j,1:3]);
    elseif idsA[1] < 3 and idsA[1] <= idsB[1] then
      edges := M.edges(kindA,idsA,rotA,posA,a[1,:],penetration[2:4],a,incidenceA,polygonA,false);
      pair := perpendicular(edges,right);
      if pair[1] <> 0 then
        j := pair[2];
        faceA := zeros(size(faceA,1),3);
        faceA[1,:] := penetration[12:14];
        faceA[2,:] := edges[pair[1],4:6];
        faceA[size(faceA,1),1] := 2;
        faceB := M.recoverFace(7,integer(right[j,4]),rotB,posB,zeros(3),b,polygonB,false);
        witnesses := clip(faceB,faceA,right[j,1:3],distance*right[j,1:3]);
      end if;
    elseif idsB[1] < 3 then
      edges := M.edges(7,idsB,rotB,posB,zeros(3),penetration[5:7],b,incidenceB,polygonB,false);
      pair := perpendicular(edges,left);
      if pair[1] <> 0 then
        j := pair[2];
        faceB := zeros(size(faceA,1),3);
        faceB[1,:] := penetration[15:17];
        faceB[2,:] := edges[pair[1],4:6];
        faceB[size(faceB,1),1] := 2;
        faceA := M.recoverFace(kindA,integer(left[j,4]),rotA,posA,a[1,:],a,polygonA,false);
        witnesses := clip(faceA,faceB,left[j,1:3],-distance*left[j,1:3]);
      end if;
    end if;
  end manifold;

  function contactsForKind
    input Real penetration[33], posA[3], posB[3], rotA[3,3], rotB[3,3], a[:,3], b[:,3];
    input Real normalA[:,3], normalB[:,3];
    input Integer incidenceA[:,:], incidenceB[size(incidenceA,1),size(incidenceA,2)];
    input Integer polygonA[:,:], polygonB[size(polygonA,1),size(polygonA,2)];
    input Integer kindA = 7;
    output Real values[4,14];
  protected
    Real witnesses[5,6], frame[3,3];
  algorithm
    values := zeros(4,14);
    values[:,5] := fill(-1.0,4);
    if penetration[1] >= 0 then
      return;
    end if;
    witnesses := manifold(penetration,posA,posB,rotA,rotB,a,b,normalA,normalB,
      incidenceA,incidenceB,polygonA,polygonB,kindA);
    frame := C.ccdContactFrame(witnesses[1,1:3]-witnesses[1,4:6]);
    for i in 1:4 loop
      if i <= witnesses[5,1] then
        values[i,1] := penetration[1];
        values[i,2:4] := 0.5*(witnesses[i,1:3]+witnesses[i,4:6]);
        values[i,5] := i-1;
        values[i,6:8] := frame[1,:];
        values[i,9:11] := frame[2,:];
        values[i,12:14] := frame[3,:];
      else
        values[i,5] := -1;
      end if;
    end for;
  end contactsForKind;

  function contacts "Original flat-profile mesh pair entry"
    input Real penetration[33], posA[3], posB[3], rotA[3,3], rotB[3,3], a[143,3], b[143,3];
    input Real normalA[278,3], normalB[278,3];
    input Integer incidenceA[143,13], incidenceB[143,13], polygonA[278,20], polygonB[278,20];
    output Real values[4,14];
  algorithm
    values := contactsForKind(penetration,posA,posB,rotA,rotB,a,b,normalA,normalB,
      incidenceA,incidenceB,polygonA,polygonB,7);
  end contacts;
end PollenManifold;
